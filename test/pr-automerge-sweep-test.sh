#!/usr/bin/env bash
# SPDX-License-Identifier: MPL-2.0
#
# Offline test for scripts/sweeps/estate-pr-automerge.sh and lib/merge-ready.sh.
# A stub `gh` serves JSON fixtures and applies each --jq expression with the
# real jq, so the expressions the sweep ships are the ones under test.
set -euo pipefail

ROOT=$(cd "$(dirname "$0")/.." && pwd)
WORK=$(mktemp -d)
trap 'rm -rf "$WORK"' EXIT
FIX="$WORK/fix"; BIN="$WORK/bin"; mkdir -p "$FIX" "$BIN"

cat > "$BIN/gh" <<'STUB'
#!/usr/bin/env bash
# gh api PATH [--jq EXPR] [--paginate] | gh pr merge|comment|close ...
if [ "$1" = "pr" ]; then printf '%s\n' "$*" >> "$FIX/pr.log"; exit 0; fi
[ "$1" = "api" ] || exit 1
echo "$*" >> "$FIX/calls.log"
shift; path=""; expr=""; gqlnum=""
while [ $# -gt 0 ]; do
  case "$1" in
    --jq) expr="$2"; shift 2 ;; --paginate) shift ;;
    -F) case "$2" in number=*) gqlnum="${2#number=}" ;; esac; shift 2 ;;
    -f) shift 2 ;;
    *) path="$1"; shift ;;
  esac
done
name="${path%%\?*}"; name="${name//\//__}"
# GraphQL: one fixture per PR number (graphql__pr_<n>.json).
[ "$path" = "graphql" ] && name="graphql__pr_${gqlnum}"
if [ -f "$FIX/$name.err" ]; then cat "$FIX/$name.err" >&2; exit 1; fi
[ -f "$FIX/$name.json" ] || { echo "gh: Not Found (HTTP 404)" >&2; exit 1; }
if [ -n "$expr" ]; then jq -r "$expr" "$FIX/$name.json"; else cat "$FIX/$name.json"; fi
STUB
chmod +x "$BIN/gh"
export PATH="$BIN:$PATH" FIX

fail() { echo "FAIL: $*" >&2; exit 1; }
put() { printf '%s\n' "$2" > "$FIX/$1.json"; }

# ── 1. merge_ready: one scenario per gate ───────────────────────────────────
# shellcheck source=../scripts/sweeps/lib/merge-ready.sh
. "$ROOT/scripts/sweeps/lib/merge-ready.sh"
R=o__r   # fixture prefix for repo o/r
ready_fixtures() {
  rm -f "$FIX"/*.err "$FIX"/*release*
  put repos__o__r '{"default_branch":"main"}'
  put "repos__o__r__commits__main__check-suites" '{"check_suites":[{"id":1,"conclusion":"success"}]}'
  put "repos__o__r__branches__main__protection__required_status_checks" '{"contexts":["ci"],"checks":[]}'
  put "repos__o__r__rules__branches__main" '[]'
  put "repos__o__r__commits__main__check-runs" '{"check_runs":[{"name":"ci","conclusion":"success"}]}'
  put "repos__o__r__commits__main__status" '{"statuses":[]}'
  put "repos__o__r__rulesets" '[]'
}
expect() { # EXPECTED_REASON_OR_EMPTY LABEL
  local got rc=0
  got=$(merge_ready o/r "${BR:-main}") || rc=$?
  if [ -z "$1" ]; then [ "$rc" -eq 0 ] || fail "$2: expected ready, got '$got'"
  else [ "$rc" -eq 1 ] && [ "$got" = "$1" ] || fail "$2: expected '$1', got rc=$rc '$got'"; fi
}

ready_fixtures;                                                                   expect "" "all gates hold"
rm "$FIX/repos__o__r__branches__main__protection__required_status_checks.json"
put repos__o__r__rules__branches__main '[]';                                      expect "no_required_checks" "404 + no rules"
put repos__o__r__rules__branches__main '[{"type":"required_status_checks","parameters":{"required_status_checks":[{"context":"ci"}]}}]'
                                                                                  expect "" "required via ruleset only"
ready_fixtures
put repos__o__r__branches__main__protection__required_status_checks '{"contexts":["ci","lint"],"checks":[]}'
                                                                                  expect "required_check_never_reported:lint" "never reported"
ready_fixtures
put repos__o__r__commits__main__check-runs '{"check_runs":[{"name":"ci","conclusion":"success"},{"name":"x","conclusion":"failure"}]}'
                                                                                  expect "default_branch_red" "red head"
ready_fixtures
put repos__o__r__rulesets '[{"id":5,"enforcement":"active"}]'
put repos__o__r__rulesets__5 '{"id":5,"bypass_actors":[{"actor_id":1}]}';         expect "ruleset_bypass_actor_present" "bypass actor"
ready_fixtures
put repos__o__r__rulesets '[{"id":5,"enforcement":"disabled"}]';                  expect "" "inactive ruleset ignored"
ready_fixtures
put repos__o__r__commits__main__check-suites '{"check_suites":[{"id":1,"conclusion":"success"},{"id":2,"conclusion":"startup_failure"}]}'
                                                                                  expect "default_branch_red" "startup_failure suite with no check run"
ready_fixtures
put repos__o__r__rulesets '[{"id":5,"enforcement":"active"}]'
put repos__o__r__rulesets__5 '{"id":5}';                                          expect "check_unavailable:rulesets" "bypass_actors omitted fails closed"
ready_fixtures
for f in "$FIX"/repos__o__r__*main*; do g="${f//__main__/__release__}"; cp "$f" "${g/__main.json/__release.json}"; done
put repos__o__r__commits__main__check-runs '{"check_runs":[{"name":"ci","conclusion":"failure"}]}'
BR=release expect "default_branch_red" "PR targets release, default branch is red"
ready_fixtures
for f in "$FIX"/repos__o__r__*main*; do g="${f//__main__/__release__}"; cp "$f" "${g/__main.json/__release.json}"; done
put repos__o__r__commits__release__check-runs '{"check_runs":[{"name":"ci","conclusion":"failure"}]}'
BR=release expect "target_branch_red" "PR target branch is red";                  ready_fixtures
for want in "rulesets?per_page=100 --paginate" "rules/branches/main?per_page=100 --paginate" "status?per_page=100 --paginate"; do
  grep -qF -- "$want" "$FIX/calls.log" || fail "lists must be paginated: missing '$want'"
done
ready_fixtures
echo "HTTP 500" > "$FIX/repos__o__r__commits__main__status.err";                  expect "check_unavailable:branch_checks" "API error fails closed"

# ── 2. end to end: plan, then execute against the live PR ───────────────────
SHA1=$(printf 'a%.0s' {1..40}); SHA2=$(printf 'b%.0s' {1..40})
pr() { # NUMBER LOGIN SHA
  jq -cn --argjson n "$1" --arg login "$2" --arg sha "$3" \
   '{number:$n,title:"Bump serde from 1.0.199 to 1.0.200",draft:false,mergeable:true,mergeable_state:"clean",
     created_at:"2026-11-01T00:00:00Z",user:{login:$login},base:{ref:"main",repo:{name:"r"}},
     head:{sha:$sha,ref:"dependabot/cargo/serde"},changed_files:1,labels:[],
     body:"Bumps [serde](https://github.com/serde-rs/serde) from 1.0.199 to 1.0.200."}'
}
threads() { # PR NODES HAS_NEXT_PAGE
  local pr="$1" nodes="$2" more="$3"
  put "graphql__pr_${pr}" "{\"data\":{\"repository\":{\"pullRequest\":{\"reviewThreads\":{\"pageInfo\":{\"hasNextPage\":${more}},\"nodes\":${nodes}}}}}}"
}
estate() { # head sha of PR 7
  put orgs__hyperpolymath__repos '[{"name":"r","fork":false,"disabled":false,"archived":false}]'
  put repos__hyperpolymath__r__pulls "[$(pr 7 'dependabot[bot]' "$1"),$(pr 8 alice "$SHA1"),$(pr 9 'dependabot[bot]' "$SHA1"),$(pr 10 'dependabot[bot]' "$SHA1"),$(pr 11 'dependabot[bot]' "$SHA1"),$(pr 12 'dependabot[bot]' "$SHA1"),$(pr 13 'dependabot[bot]' "$SHA1"),$(pr 14 'dependabot[bot]' "$SHA1"),$(pr 15 'dependabot[bot]' "$SHA1"),$(pr 16 'dependabot[bot]' "$SHA1"),$(pr 17 'dependabot[bot]' "$SHA1"),$(pr 18 'dependabot[bot]' "$SHA1"),$(pr 19 'dependabot[bot]' "$SHA1")]"
  put repos__hyperpolymath__r '{"archived":false,"default_branch":"main"}'
  put repos__hyperpolymath__r__pulls__7 "$(pr 7 'dependabot[bot]' "$1")"
  put repos__hyperpolymath__r__pulls__8 "$(pr 8 alice "$SHA1")"
  put repos__hyperpolymath__r__pulls__9 "$(pr 9 'dependabot[bot]' "$SHA1")"
  put repos__hyperpolymath__r__pulls__10 "$(pr 10 'dependabot[bot]' "$SHA1")"
  put repos__hyperpolymath__r__pulls__10__files '[{"filename":"package-lock.json","patch":"@@ -1 +1 @@\n-\"v\": \"1\"\n+\"v\": \"2\""}]'
  put repos__hyperpolymath__r__pulls__11 "$(pr 11 'dependabot[bot]' "$SHA1")"
  put repos__hyperpolymath__r__pulls__11__files '[{"filename":"docs/go.sum","patch":"@@ -1 +1 @@\n-h1:old\n+h1:new"}]'
  put repos__hyperpolymath__r__pulls__12 "$(pr 12 'dependabot[bot]' "$SHA1")"
  put repos__hyperpolymath__r__pulls__12__files '[{"filename":"docs/guide.md","patch":"@@ -1 +1 @@\n-old\n+new"}]'
  put repos__hyperpolymath__r__pulls__13 "$(pr 13 'dependabot[bot]' "$SHA1")"
  put repos__hyperpolymath__r__pulls__13__files '[{"filename":"yarn.lock","patch":"@@ -1 +1 @@\n-a@1:\n+a@2:"}]'
  put repos__hyperpolymath__r__pulls__14 "$(pr 14 'dependabot[bot]' "$SHA1")"
  put repos__hyperpolymath__r__pulls__14__files '[{"filename":"docs/yarn.lock","patch":"@@ -1 +1 @@\n-a@1:\n+a@2:"}]'
  put repos__hyperpolymath__r__pulls__15 "$(pr 15 'dependabot[bot]' "$SHA1")"
  put repos__hyperpolymath__r__pulls__15__files '[{"filename":"poetry.lock","patch":"@@ -1 +1 @@\n-version = \"1\"\n+version = \"2\""}]'
  put repos__hyperpolymath__r__pulls__16 "$(pr 16 'dependabot[bot]' "$SHA1")"
  put repos__hyperpolymath__r__pulls__16__files '[{"filename":"docs/package.json","patch":"@@ -1 +1 @@\n-\"a\": \"1\"\n+\"a\": \"2\""}]'
  put repos__hyperpolymath__r__pulls__17 "$(pr 17 'dependabot[bot]' "$SHA1")"
  put repos__hyperpolymath__r__pulls__17__files '[{"filename":"requirements.txt","patch":"@@ -1 +1 @@\n-a==1.0\n+a==1.1"}]'
  # A workflow edit that is not a pin substitution is `meta` (the decision
  # contract): a doc file under .github/workflows/ is otherwise meta_only.
  put repos__hyperpolymath__r__pulls__18 "$(pr 18 'dependabot[bot]' "$SHA1")"
  put repos__hyperpolymath__r__pulls__18__files '[{"filename":".github/workflows/README.md","patch":"@@ -1 +1 @@\n-old\n+new"}]'
  put repos__hyperpolymath__r__pulls__19 "$(pr 19 'dependabot[bot]' "$SHA1")"
  put repos__hyperpolymath__r__pulls__19__files '[{"filename":".github/workflows/ci.yml","patch":"@@ -1 +1 @@\n-    runs-on: a\n+    runs-on: b"}]'
  put repos__hyperpolymath__r__pulls__9__files '[{"filename":"go.sum","patch":"@@ -1 +1 @@\n-h1:old\n+h1:new"}]'
  put search__issues '{"total_count":2}'
  for n in 7 8; do put "repos__hyperpolymath__r__pulls__${n}__files" '[{"filename":"Cargo.lock","patch":"@@ -1 +1 @@\n-version = \"1.0.199\"\n+version = \"1.0.200\""}]'; done
  # R6: every PR's review threads resolved unless a case says otherwise
  for n in 7 8 9 10 11 12 13 14 15 16 17 18 19; do threads "$n" '[{"isResolved":true}]' false; done
  # the merge_ready fixtures, for hyperpolymath/r
  for f in "$FIX"/repos__o__r__*; do cp "$f" "${f/repos__o__r__/repos__hyperpolymath__r__}"; done
}
ready_fixtures
run() { (cd "$WORK" && "$ROOT/scripts/sweeps/estate-pr-automerge.sh" --out "$WORK/out" --cache "$WORK/cache" "$@" 2>"$WORK/log") || [ $? -eq 2 ]; }
disp() { jq -r --argjson n "$1" 'select(.pr.number == $n) | .disposition + "/" + .blocked_by' "$WORK/out/pr-decisions.jsonl"; }

estate "$SHA1"; run
[ "$(disp 7)" = "auto_merge/awaiting_required_checks" ] || fail "PR 7 should be auto_merge, got $(disp 7)"
[ "$(disp 8)" = "flag/not_a_dependency_bot" ] || fail "PR 8 should be flagged, got $(disp 8)"
[ "$(disp 9)" = "flag/not_unambiguously_classifiable" ] || fail "go.sum is not a lockfile: PR 9 must be flagged, got $(disp 9)"
[ "$(disp 10)" = "flag/not_unambiguously_classifiable" ] || fail "package-lock.json is not a lockfile here: PR 10 must be flagged, got $(disp 10)"
[ "$(disp 11)" = "flag/not_unambiguously_classifiable" ] || fail "docs/go.sum is not documentation: PR 11 must be flagged, got $(disp 11)"
[ "$(disp 12)" = "auto_merge/awaiting_required_checks" ] || fail "docs/guide.md stays documentation: PR 12 must be auto_merge, got $(disp 12)"
for n in 13 14 15; do
  [ "$(disp $n)" = "flag/not_unambiguously_classifiable" ] || fail "yarn.lock and poetry.lock are not auto-merged: PR $n must be flagged, got $(disp $n)"
done
for n in 16 17; do
  [ "$(disp $n)" = "flag/dependency_manifest_not_lockfile" ] || fail "a dependency manifest is never documentation: PR $n must be flagged, got $(disp $n)"
done
level() { jq -r --argjson n "$1" 'select(.pr.number == $n) | .change_level' "$WORK/out/pr-decisions.jsonl"; }
[ "$(disp 18)" = "flag/meta_no_pin_exemption" ] || fail "a doc under .github/workflows/ is meta, not auto_merge: PR 18 got $(disp 18)"
for n in 18 19; do
  [ "$(level $n)" = "meta" ] || fail "a non-pin workflow edit is change_level meta: PR $n got $(level $n)"
done
[ "$(level 12)" != "meta" ] || fail "docs/guide.md is not a workflow edit: PR 12 must not be meta"
cp "$WORK/out/pr-decisions.jsonl" "$WORK/plan.jsonl"

rm -f "$FIX/pr.log"; run --execute --from "$WORK/plan.jsonl"
grep -q "pr merge 7 --repo hyperpolymath/r --squash --auto --delete-branch --match-head-commit $SHA1" "$FIX/pr.log" \
  || fail "PR 7 should merge, bound to its head SHA"
grep -q "pr merge 8" "$FIX/pr.log" && fail "human PR must never merge"

rm -f "$FIX/pr.log"; estate "$SHA2"; run --execute --from "$WORK/plan.jsonl"
! grep -q "pr merge 7 " "$FIX/pr.log" 2>/dev/null || fail "head moved after the plan: PR 7 may not merge"

estate "$SHA1"; rm "$FIX/repos__hyperpolymath__r__pulls__7__files.json"
rm -f "$FIX/pr.log"; run --execute --from "$WORK/plan.jsonl"
! grep -q "pr merge 7 " "$FIX/pr.log" 2>/dev/null || fail "unreadable live diff: PR 7 may not merge"

estate "$SHA1"; rm "$FIX/repos__hyperpolymath__r__branches__main__protection__required_status_checks.json"
put repos__hyperpolymath__r__rules__branches__main '[]'
rm -f "$FIX/pr.log"; run --execute --from "$WORK/plan.jsonl"
[ ! -f "$FIX/pr.log" ] || fail "no required checks: --auto would merge unchecked"
grep -q "no_required_checks" "$WORK/log" || fail "skip reason must be logged"

MERGE7="pr merge 7 "
# R6: an open review thread, an unreadable answer, or an unread second
# page each stop the merge, with the reason logged.
estate "$SHA1"; threads 7 '[{"isResolved":true},{"isResolved":false}]' false
rm -f "$FIX/pr.log"; run --execute --from "$WORK/plan.jsonl"
! grep -q "$MERGE7" "$FIX/pr.log" 2>/dev/null || fail "unresolved review thread: PR 7 may not merge"
grep -q "unresolved_review_threads:1" "$WORK/log" || fail "unresolved thread count must be logged"

estate "$SHA1"; echo "gh: HTTP 502" > "$FIX/graphql__pr_7.err"
rm -f "$FIX/pr.log"; run --execute --from "$WORK/plan.jsonl"; rm -f "$FIX/graphql__pr_7.err"
! grep -q "$MERGE7" "$FIX/pr.log" 2>/dev/null || fail "unreadable review threads: PR 7 may not merge"
grep -q "check_unavailable:review_threads" "$WORK/log" || fail "unreadable threads must be logged"

estate "$SHA1"; threads 7 '[{"isResolved":true}]' true
rm -f "$FIX/pr.log"; run --execute --from "$WORK/plan.jsonl"
! grep -q "$MERGE7" "$FIX/pr.log" 2>/dev/null || fail "unread second page of threads: PR 7 may not merge"

# Back to all resolved: PR 7 merges again (the gate is not a blanket block).
estate "$SHA1"; rm -f "$FIX/pr.log"; run --execute --from "$WORK/plan.jsonl"
grep -q "$MERGE7" "$FIX/pr.log" || fail "resolved threads: PR 7 should merge"

# R3: a PR not authored by a dependency bot (e.g. the template upgrade wave)
# is never auto-merged, whatever its content.
[[ "$(disp 8)" == "flag/not_a_dependency_bot" ]] || fail "R3: a human or wave PR must be flagged, got $(disp 8)"
grep -q "pr merge 8" "$FIX/pr.log" && fail "R3: a non-bot PR must never merge"

# Licence-path parity with PrAutomerge.licence_path?/1 (same cases in
# test/rules/pr_automerge_test.exs): contains-match, any case.
# Extract the function to a file and source it: no eval, and the code
# under test is exactly the shipped function text.
sed -n '/^is_licence_path() {/,/^}/p' "$ROOT/scripts/sweeps/estate-pr-automerge.sh" > "$WORK/is_licence_path.sh"
# shellcheck disable=SC1091
. "$WORK/is_licence_path.sh"
for p in LICENSE LICENSES/MPL-2.0.txt docs/LICENSES/x.txt THIRD_PARTY_LICENSES License.md NOTICE REUSE.toml; do
  is_licence_path "$p" || fail "licence path not vetoed: $p"
done
for p in Cargo.toml README.md; do
  ! is_licence_path "$p" || fail "not a licence path: $p"
done

echo "ok: pr-automerge sweep"
