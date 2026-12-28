#!/usr/bin/env bash
# SPDX-License-Identifier: MPL-2.0
#
# The built escript must scan a tree whose file names are not valid UTF-8:
# complete, report each such file in every format with an unambiguous escape,
# and exit 2 (never 1, which means "findings exist") when it crashes.
#
# Usage: tests/escript-non-utf8-test.sh [path-to-escript]   (default: ./hypatia)
# Needs: jq, and a file system that accepts arbitrary bytes in names.
#
# The single-quoted `\x` and `%` strings below are the literal output expected.
# shellcheck disable=SC1003

set -uo pipefail
cd -- "$(dirname -- "$0")/.." || exit 1

escript="$(realpath -- "${1:-./hypatia}")"
[[ -x "$escript" ]] || { echo "FATAL: no escript at $escript (run: mix escript.build)" >&2; exit 1; }
command -v jq >/dev/null || { echo "FATAL: jq required" >&2; exit 1; }

work="$(mktemp -d)"
trap 'rm -rf -- "$work"' EXIT
tree="$work/tree"
source='import os'
shown='src/bad\xE9.py' # how bad<E9>.py must be written
mkdir -p "$tree/src" "$tree/.github/workflows" "$tree/$(printf 'd\xe9')"
printf '%s\n' "$source" > "$tree/src/$(printf 'bad\xe9.py')"
printf '%s\n' "$source" > "$tree/$(printf 'root\xe9.py')"
# Non-UTF-8 contents must not stop the Elixir parser rule either.
printf '# \xff\nx = 1\n' > "$tree/src/latin1.ex"
printf '%s\n' "$source" > "$tree/$(printf 'd\xe9')/inner.py"
# A valid name that spells the escape itself must not collide with bad<E9>.py.
printf '%s\n' "$source" > "$tree/src/"'bad\xE9.py'
printf '%s\n' "$source" > "$tree/src/$(printf 'caf\xc3\xa9.py')"
# Listed, not found by `find`: a dropped name would lose this finding.
printf 'on: push\njobs:\n  a:\n    runs-on: ubuntu-latest\n    steps:\n      - run: true\n' \
  > "$tree/.github/workflows/$(printf 'w\xe9.yml')"

failures=0
ok() { local name="$1"; echo "ok    $name"; }
bad() { local name="$1"; echo "FAIL  $name" >&2; failures=$((failures + 1)); }
check() { local name="$1"; shift; if "$@"; then ok "$name"; else bad "$name"; fi; }
has() { local file="$1" text="$2"; grep -qF -- "$text" "$file"; }

run() { # run <format> [extra args...]; sets rc, fills $work/out and $work/err
  local format="$1"; shift
  (cd "$tree" && "$escript" scan . --format "$format" "$@") >"$work/out" 2>"$work/err"
  rc=$?
}

valid_utf8() { local file="$1"; iconv -f UTF-8 -t UTF-8 "$file" >/dev/null 2>&1; }

for locale in C C.UTF-8; do
  export LC_ALL="$locale"

  run json --exit-zero
  check "$locale json: exit 0 with --exit-zero (got $rc)" test "$rc" -eq 0
  files="$(jq -r '.[].file' "$work/out" 2>/dev/null)"
  for want in "$shown" 'src/bad\\xE9.py' 'root\xE9.py' 'd\xE9/inner.py' '.github/workflows/w\xE9.yml'; do
    check "$locale json: reports $want" grep -qF -- "$want" <<<"$files"
  done
  check "$locale json: escaped entries are marked" \
    jq -e 'any(.[]; (.file | endswith("src/bad\\xE9.py")) and .file_escaped == true)' "$work/out" >/dev/null
  check "$locale json: ordinary entries are not marked" \
    jq -e 'all(.[]; (.file | test("\\\\")) or (has("file_escaped") | not))' "$work/out" >/dev/null

  check "$locale json: output is UTF-8" valid_utf8 "$work/out"
  check "$locale json: a valid non-ASCII name is unchanged" grep -qF -- "$(printf 'src/caf\xc3\xa9.py')" <<<"$files"

  run json
  check "$locale json: exit 1 without --exit-zero (got $rc)" test "$rc" -eq 1

  run sarif --exit-zero
  check "$locale sarif: exit 0 (got $rc)" test "$rc" -eq 0
  uris="$(jq -r '.runs[0].results[].locations[0].physicalLocation.artifactLocation.uri' "$work/out" 2>/dev/null)"
  for want in 'src/bad%E9.py' "$shown" 'root%E9.py' 'd%E9/inner.py' '.github/workflows/w%E9.yml'; do
    # The literal-backslash name is a valid URI input; SARIF turns `\` into `/`.
    [[ "$want" == "$shown" ]] && want='src/bad/xE9.py'
    check "$locale sarif: reports $want" grep -qF -- "$want" <<<"$uris"
  done

  run github --exit-zero
  check "$locale github: exit 0 (got $rc)" test "$rc" -eq 0
  check "$locale github: output is UTF-8" valid_utf8 "$work/out"
  check "$locale github: reports the bad name" has "$work/out" "$shown"

  run text --exit-zero
  check "$locale text: exit 0 (got $rc)" test "$rc" -eq 0
  check "$locale text: reports the bad name" has "$work/err" "$shown"

  "$escript" report "$tree" --exit-zero >"$work/out" 2>"$work/err"; rc=$?
  check "$locale report: exit 0 (got $rc)" test "$rc" -eq 0
  check "$locale report: reports the bad name" has "$work/out" "$shown"

  # Every rule module, opt-in ones included, survives these names.
  run json --exit-zero --rules "supply_chain,dogfooding,audit_prevention,branch_protection"
  check "$locale opt-in rules: exit 0 (got $rc)" test "$rc" -eq 0

  # Any unexpected crash is exit 2, with --exit-zero too.
  run json --exit-zero --rules "no_such_rule_module_zzz"
  check "$locale crash: exit 2 (got $rc)" test "$rc" -eq 2
  check "$locale crash: says it crashed" has "$work/err" "[hypatia] error:"
done

if ((failures > 0)); then
  echo "escript-non-utf8: $failures failure(s)" >&2
  exit 1
fi
echo "escript-non-utf8: all checks passed"
