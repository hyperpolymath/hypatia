#!/usr/bin/env bash
# SPDX-License-Identifier: MPL-2.0
# SPDX-FileCopyrightText: 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
#
# proof-ledger.sh — the machine proof ledger (verification/proof-ledger.jsonl)
# is canonical; the Proof Ledger table in verification/PROOF-STATUS.adoc is
# rendered from it (README-EXPLAINME-STANDARD section 5, rule 1).
#
#   proof-ledger.sh check          validate the ledger against its rules and the tree
#   proof-ledger.sh claims         every census README, AFFIRMATION or EXPLAINME quotes is the ledger's
#   proof-ledger.sh receipt LANE pass|fail FILE... [-- k=v...]   append receipts ($PROOF_RECEIPTS)
#   proof-ledger.sh derive LANES [RECEIPTS]  each row in LANES must say what the receipts make it
#   proof-ledger.sh render         print the AsciiDoc block for PROOF-STATUS.adoc
#   proof-ledger.sh render --check fail if PROOF-STATUS.adoc holds a different block
#   proof-ledger.sh render --write replace the block in PROOF-STATUS.adoc
#
# One JSON object per line, I-JSON serialised as JCS (RFC 8785): keys sorted,
# no insignificant whitespace, one final LF. The ledger is held to a profile
# in which `jq -cS` output IS the JCS form: ASCII strings and no numbers.
#
# Status vocabulary (closed; PROOF-POLICY section 5 gives the upper-case
# labels): proven, proven-with-postulates, argued, tested-only, open.
# Proof Witness Grades (PROOF-POLICY section 8) are recorded for theory rows
# only: 3, 2i, 2ii, 1 or ungraded. A grade is computed from the row's legs,
# never asserted (section 8.4). A leg (rocq, lean, or other for a
# foundation-diverse witness) counts when its kernel accepted it (proven or
# proven-with-postulates) and its statement correspondence is reconciled
# (section 8.2). PWG-1 needs a current per-commit receipt for every witness;
# this ledger records none yet, so PWG-1 is refused.
#
# The policy this gate enforces is pinned by repository, path and full
# commit in POLICY_PIN (PROOF-POLICY section 7). Moving the pin is a
# reviewed change; the check fails when the pin is missing or malformed.
#
# Exit: 0 = ledger valid (and the block current, for render --check);
#       1 = invalid or stale; 2 = usage or IO error.

set -euo pipefail

LEDGER="${PROOF_LEDGER:-verification/proof-ledger.jsonl}"
DOC="${PROOF_STATUS_DOC:-verification/PROOF-STATUS.adoc}"
BEGIN_MARK='// BEGIN GENERATED: scripts/proof-ledger.sh render (do not edit by hand)'
END_MARK='// END GENERATED: proof ledger'
AGDA_PROFILE='--safe --without-K --cubical-compatible'
# PROOF-POLICY section 7: repository, path and full 40-character commit.
POLICY_PIN="${PROOF_POLICY_PIN-metadatastician/standards 3-practice/PROOF-POLICY.adoc b8f60511e76c9015d86990317162dce653c92fe1}"

# `receipt` and `ipkg-files` run from proof subdirectories and need no ledger.
need_ledger() { [ -f "$LEDGER" ] || { echo "::error::proof-ledger: $LEDGER not found"; exit 2; }; }

# Validate ledger serialisation, schema, policy grades and referenced files
# and names. Return 1 for detected violations; an empty ledger exits 1.
check() {
  local fails=0 n=0 line id unparsed=0
  if ! [[ "$POLICY_PIN" =~ ^[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+\ [^\ ]+\.adoc\ [0-9a-f]{40}$ ]]; then
    echo "::error::proof-ledger: the PROOF-POLICY pin is missing or malformed ('$POLICY_PIN'); it names repository, path and full commit (section 7)"
    fails=$((fails + 1))
  fi
  # Byte profile: every line is its own `jq -cS` rendering, ASCII only, and
  # the file ends in exactly one LF.
  if LC_ALL=C grep -nP '[^\x00-\x7F]' "$LEDGER" >/dev/null; then
    echo "::error::proof-ledger: non-ASCII byte in $LEDGER (the profile is ASCII so that jq -cS is JCS)"; fails=$((fails + 1))
  fi
  if [ -n "$(tail -c1 "$LEDGER")" ] || [ -z "$(tail -c2 "$LEDGER" | head -c1)" ]; then
    echo "::error::proof-ledger: $LEDGER must end in exactly one LF"; fails=$((fails + 1))
  fi
  while IFS= read -r line; do
    n=$((n + 1))
    if ! canon=$(jq -cS . <<<"$line" 2>/dev/null); then
      echo "::error::proof-ledger: line $n is not JSON"; fails=$((fails + 1)); unparsed=1
    elif [ "$(jq -r type <<<"$canon")" != object ]; then
      echo "::error::proof-ledger: line $n is not a JSON object"; fails=$((fails + 1)); unparsed=1
    elif [ "$canon" != "$line" ]; then
      echo "::error::proof-ledger: line $n is not in canonical (jq -cS / JCS) form"; fails=$((fails + 1))
    fi
  done < "$LEDGER"
  [ "$n" -gt 0 ] || { echo "::error::proof-ledger: $LEDGER has no rows"; exit 1; }
  # The schema pass reads every line as a JSON object; a line that is not one
  # would abort it, so stop here with the lines named.
  if [ "$unparsed" -eq 1 ]; then
    echo "proof-ledger: INVALID ($fails problem(s)) in $LEDGER"
    return 1
  fi

  # Schema and status rules, one message per broken rule.
  local errs
  errs=$(jq -r --arg agda "$AGDA_PROFILE" '
    def need(k; t): if (has(k) and (.[k] | type) == t) then empty else "\(.id // "?"): field \(k) must be a \(t)" end;
    # Field types first: a row with a missing or mistyped field gets only
    # those messages, since the rules below assume the types.
    . as $r
    | [ need("id"; "string"), need("kind"; "string"), need("obligation"; "string"),
        need("status"; "string"), need("checker"; "string"), need("file"; "string"),
        need("names"; "array"), need("axioms"; "array"), need("bounds"; "string"),
        need("trust_boundary"; "string"), need("lane"; "string"),
        (if any(.names[]?, .axioms[]?; type != "string") then "\(.id // "?"): names and axioms hold strings" else empty end) ] as $te
    | if ($te | length) > 0 then $te[] else
      ( [keys[] | select(IN("id","kind","obligation","status","checker","file","names","axioms","bounds","trust_boundary","lane","pwg","foundation_diverse","legs") | not)]
        | if length > 0 then "\($r.id): unknown field(s) \(join(", "))" else empty end ),
      # The lane is the CI job whose receipt decides the status (`derive`):
      # a proof lane can only make a row proven, a test lane tested-only, and
      # a row with no lane is argued or open.
      ( if IN(.lane; "idris2", "agda", "agda-neural", "verdicts", "leanhole", "tlc", "exunit", "none") then empty
        else "\(.id): lane \(.lane) is not idris2, agda, agda-neural, verdicts, leanhole, tlc, exunit or none" end ),
      ( if (.lane == "none") != (.checker == "-") then "\(.id): a row has a checker exactly when it has a lane" else empty end ),
      ( if IN(.lane; "idris2", "agda", "agda-neural") and (IN(.status; "proven", "proven-with-postulates") | not)
        then "\(.id): lane \(.lane) is a proof lane; its row is proven or proven-with-postulates" else empty end ),
      ( if IN(.lane; "verdicts", "leanhole", "tlc", "exunit") and .status != "tested-only"
        then "\(.id): lane \(.lane) is a test lane; its row is tested-only" else empty end ),
      ( if .lane == "none" and (IN(.status; "argued", "open") | not)
        then "\(.id): a row with no lane is argued or open" else empty end ),
      # The profile in which jq -cS is JCS has no numbers anywhere, and a
      # control character would break the rendered table.
      ( if [.. | numbers] | length > 0 then "\(.id): the ledger profile holds no numbers (write them as strings)" else empty end ),
      ( if [.. | strings | select(any(explode[]; . < 32 or . == 127))] | length > 0 then "\(.id): a string holds a control character" else empty end ),
      ( if .checker == "" or .obligation == "" or .trust_boundary == "" then "\(.id): checker, obligation and trust_boundary are not empty (use - for no checker)" else empty end ),
      ( if (.id | test("^[a-z0-9]+(-[a-z0-9]+)*$")) then empty else "\(.id): id must be lower-case words joined by -" end ),
      ( if IN(.kind; "engineering", "theory") then empty else "\(.id): kind must be engineering or theory" end ),
      ( if IN(.status; "proven", "proven-with-postulates", "argued", "tested-only", "open") then empty
        else "\(.id): status \(.status) is outside the closed vocabulary" end ),
      ( if (.status == "proven" or .status == "proven-with-postulates") and .checker == "-" then "\(.id): a proven row names its checker" else empty end ),
      ( if .status == "proven" and (.axioms | length) > 0 then "\(.id): proven rests on no axioms; with \(.axioms | join(", ")) it is proven-with-postulates" else empty end ),
      ( if .status == "proven-with-postulates" and (.axioms | length) == 0 then "\(.id): proven-with-postulates lists its axioms" else empty end ),
      ( if .status != "proven" and .status != "proven-with-postulates" and (.axioms | length) > 0 then "\(.id): only a proven row carries axioms" else empty end ),
      ( if .status == "tested-only" and .bounds == "" then "\(.id): tested-only gives its bounds" else empty end ),
      ( if .status != "tested-only" and .bounds != "" then "\(.id): only a tested-only row has bounds" else empty end ),
      ( if .status != "open" and .file == "-" then "\(.id): only an open row may have no file" else empty end ),
      ( if .file != "-" and (.names | length) == 0 then "\(.id): a row with a file names what it rests on in that file" else empty end ),
      # Evidence lives in this tree: an absolute path or a .. step would let a
      # row rest on a file outside the checkout, and on the runner it happens
      # to run on.
      ( if .file == "" then "\(.id): file is empty; an open row with no file writes -" else empty end ),
      ( if .file != "-" and .file != "" and any(.file | split("/")[]; IN(.; "", ".", "..")) then "\(.id): file \(.file) must be a canonical repository path: no leading /, and no empty, . or .. segment" else empty end ),
      ( if any(.names[], .axioms[]; test("\\S") | not) then "\(.id): names and axioms hold non-blank strings" else empty end ),
      ( if .kind == "theory" then
          ( if IN(.pwg; "3", "2i", "2ii", "1", "ungraded") then empty else "\(.id): a theory row records pwg as 3, 2i, 2ii, 1 or ungraded" end ),
          ( if (.foundation_diverse | type) == "boolean" then empty else "\(.id): a theory row records foundation_diverse" end ),
          ( if (.legs | type) == "array" then
              # A leg: {prover, route, status, correspondence, axioms}; every
              # field is checked, since the grade is computed from them.
              ( .legs[] | . as $l
                | if type != "object" then "\($r.id): a leg is an object"
                  else
                    ( [keys[] | select(IN("prover","route","status","correspondence","axioms") | not)]
                      | if length > 0 then "\($r.id): unknown leg field(s) \(join(", "))" else empty end ),
                    ( if IN($l.prover; "rocq", "lean", "other") then empty else "\($r.id): a leg prover is rocq, lean or other" end ),
                    ( if IN($l.route; "transported", "re-proved") then empty else "\($r.id): a leg route is transported or re-proved" end ),
                    ( if IN($l.status; "proven", "proven-with-postulates", "assumed", "waived", "unavailable", "bridge-pending") then empty
                      else "\($r.id): a leg status is proven, proven-with-postulates, assumed, waived, unavailable or bridge-pending" end ),
                    ( if IN($l.correspondence; "reconciled", "pending") then empty else "\($r.id): a leg correspondence is reconciled or pending" end ),
                    ( if ($l.axioms | type) == "array" and all($l.axioms[]; type == "string") then empty else "\($r.id): a leg lists its axioms as strings" end ),
                    ( if $l.status == "proven" and ($l.axioms | length) > 0 then "\($r.id): a proven leg rests on no axioms" else empty end ),
                    ( if ($l.axioms | type) == "array" and any($l.axioms[]; type == "string" and (test("\\S") | not)) then "\($r.id): a leg names each axiom with a non-blank string" else empty end ),
                    ( if $l.status == "proven-with-postulates" and (($l.axioms | type) != "array" or ($l.axioms | length) == 0) then "\($r.id): a proven-with-postulates leg lists its axioms" else empty end )
                  end )
            else "\(.id): a theory row records its legs" end ),
          # The grade the legs support (section 8.2), compared with the one
          # recorded: a grade is computed, never asserted.
          ( def counts: type == "object" and IN(.status; "proven", "proven-with-postulates") and .correspondence == "reconciled";
            def counted(p): [.legs[]? | select(counts and .prover == p)] | length > 0;
            (if ((.status == "proven" or .status == "proven-with-postulates")
                 and (.checker | contains("Agda")) and (.checker | contains($agda))) | not then "ungraded"
             elif counted("rocq") and counted("lean") then "2ii"
             elif counted("rocq") or counted("lean") then "2i"
             else "3" end) as $grade
            | if .pwg == "1" then "\(.id): PWG-1 needs a current per-commit receipt for every witness, which this ledger does not record (section 8.2)"
              elif .pwg != $grade then
                (if $grade == "ungraded" and .pwg != "ungraded"
                 then "\(.id): PWG-\(.pwg) needs an Agda proof that is proven or proven-with-postulates under the PROOF-POLICY 2.1 invocation (\($agda)); the legs support ungraded"
                 else "\(.id): pwg is \(.pwg), and the legs support \(if $grade == "ungraded" then "ungraded" else "PWG-" + $grade end)" end)
              else empty end ),
          ( if (.foundation_diverse == true) != ([.legs[]? | select(type == "object" and .prover == "other" and IN(.status; "proven", "proven-with-postulates") and .correspondence == "reconciled")] | length > 0)
            then "\(.id): foundation_diverse is true exactly when an other-foundation leg counts (section 8.3)" else empty end )
        else
          ( if has("pwg") or has("legs") or has("foundation_diverse") then "\(.id): pwg, legs and foundation_diverse belong to theory rows" else empty end )
        end )
      end
  ' "$LEDGER")
  if [ -n "$errs" ]; then
    while IFS= read -r e; do echo "::error::proof-ledger: $e"; done <<<"$errs"
    fails=$((fails + $(wc -l <<<"$errs")))
  fi
  local dups
  dups=$(jq -r '.id' "$LEDGER" | sort | uniq -d)
  if [ -n "$dups" ]; then echo "::error::proof-ledger: duplicate id(s): $dups"; fails=$((fails + 1)); fi

  # Currency against the tree: the file exists, and every name it rests on
  # is in it (a renamed proof turns this red).
  # Evidence is committed: the file is in git's index as a regular file
  # (mode 100644 or 100755). An untracked file (.git/HEAD, a runner's scratch
  # file), a committed symlink (120000, which -f and grep would follow out of
  # the tree) and a gitlink (160000, a commit, whatever sits at its path) are
  # refused, whatever the path looks like.
  if ! git rev-parse --is-inside-work-tree >/dev/null 2>&1; then
    echo "::error::proof-ledger: check needs a git checkout, to confirm each file is committed"; return 1
  fi
  # One read of the index for the whole check: path -> mode.
  local -A index_mode=()
  local entry meta path
  while IFS= read -r -d '' entry; do
    meta=${entry%%$'\t'*}; path=${entry#*$'\t'}
    index_mode["$path"]=${meta%% *}
  done < <(git ls-files -s -z)
  local file name mode
  # Fields are joined with the unit separator (0x1F): unlike a tab it is not
  # IFS white space, so an empty field is kept rather than collapsed, and the
  # control-character rule above keeps it out of every field.
  while IFS=$'\x1f' read -r id file name; do
    mode=${index_mode["$file"]:-}
    if [ -z "$mode" ]; then
      echo "::error::proof-ledger: $id names $file, which is not a file committed to this repository"; fails=$((fails + 1)); continue
    fi
    if [ "$mode" = 120000 ]; then
      echo "::error::proof-ledger: $id names $file, which is a symlink; name the file it points to"; fails=$((fails + 1)); continue
    fi
    if [ "$mode" != 100644 ] && [ "$mode" != 100755 ]; then
      echo "::error::proof-ledger: $id names $file, which git records with mode $mode, not as a regular file"; fails=$((fails + 1)); continue
    fi
    if [ ! -f "$file" ]; then
      echo "::error::proof-ledger: $id names $file, which does not exist"; fails=$((fails + 1)); continue
    fi
    if [ -n "$name" ] && ! grep -qwF -- "$name" "$file"; then
      echo "::error::proof-ledger: $id says $file holds '$name', and it does not (renamed or removed?)"; fails=$((fails + 1))
    fi
  done < <(jq -r 'select((.file | type) == "string" and .file != "-" and .file != "" and (.names | type) == "array") | .id as $i | .file as $f | if (.names | length) == 0 then [$i, $f, ""] else (.names[] | [$i, $f, .]) end | join("\u001f")' "$LEDGER")

  if [ "$fails" -gt 0 ]; then
    echo "proof-ledger: INVALID ($fails problem(s)) in $LEDGER"
    return 1
  fi
  echo "proof-ledger: $n rows valid; $(census)"
}

# A census, never a percentage (PROOF-POLICY 8.4, README-EXPLAINME 5 rule 2).
census() {
  jq -rs '
    def c(s): [.[] | select(.status == s)] | length;
    def g(p): [.[] | select(.kind == "theory" and .pwg == p)] | length;
    "\(c("proven")) proven of \(length); \(c("proven-with-postulates")) proven-with-postulates, \(c("tested-only")) tested-only, \(c("argued")) argued, \(c("open")) open. Theory rows: \([.[] | select(.kind == "theory")] | length) (PWG-1 \(g("1")), PWG-2ii \(g("2ii")), PWG-2i \(g("2i")), PWG-3 \(g("3")), ungraded \(g("ungraded")))."
  ' "$LEDGER"
}

# Write the generated AsciiDoc block, including markers, to standard output;
# this function does not validate the ledger or update the document.
render() {
  printf '%s\n' "$BEGIN_MARK"
  printf '%s\n' '[[proof-ledger]]'
  printf '%s\n' '=== Proof Ledger'
  printf '\n'
  # shellcheck disable=SC2016  # the backticks are AsciiDoc, printed literally
  printf 'Rendered from `+%s+`, which is canonical: where this table and the\n' "$LEDGER"
  printf 'ledger disagree, the ledger wins and this table is regenerated. No status\n'
  printf 'is typed in unchecked: each checker job derives its rows from that run'"'"'s\n'
  # shellcheck disable=SC2016  # AsciiDoc backticks, printed literally
  printf 'receipts (`+scripts/proof-ledger.sh derive+`) and fails on an overclaim or\n'
  printf 'a stale underclaim.\n'
  # shellcheck disable=SC2016  # the backticks are AsciiDoc, printed literally
  printf 'Checked against PROOF-POLICY as pinned by `+%s+`.\n' "$POLICY_PIN"
  printf '\n'
  printf '*Census:* %s\n' "$(census)"
  printf '\n'
  printf '%s\n' '[cols="3,1,2,2,2",options="header"]'
  printf '%s\n' '|==='
  printf '%s\n' '|Obligation |Status |Checker (version, flags) |Where |Trust boundary'
  jq -r '
    def esc: gsub("\\|"; "{vbar}");
    def code: "`+" + . + "+`";
    "\n|" + (.obligation | esc)
    + "\n|" + .status
      + (if (.axioms | length) > 0 then " (" + (.axioms | join(", ")) + ")" else "" end)
      + (if .kind == "theory" then (if .pwg == "ungraded" then ", ungraded" else ", PWG-" + .pwg end)
           + (if .foundation_diverse then " +foundation-diverse" else "" end) else "" end)
    + "\n|" + (if .checker == "-" then "-" else (.checker | esc) end)
    + "\n|" + (if .file == "-" then "-" else (.file | code) + (if (.names | length) > 0 then ": " + (.names | map(code) | join(", ")) else "" end) end)
    + "\n|" + (.trust_boundary | esc)
      + (if .bounds != "" then ". Bounds: " + (.bounds | esc) else "" end)
  ' "$LEDGER"
  printf '%s\n' '|==='
  printf '%s\n' "$END_MARK"
}

# Receipts: one JCS line per checked file, written by the CI job that checked
# it, to $PROOF_RECEIPTS. `receipt LANE RESULT FILE... [-- key=value...]`.
# Extra fields carry what the status depends on (TLC's state count and depth).
RECEIPTS="${PROOF_RECEIPTS:-proof-receipts.jsonl}"
# Append one canonical JSON receipt per FILE to RECEIPTS, without checking
# file existence. Arguments after -- add string fields as key=value pairs;
# lane, result and file take precedence over extra fields with those names.
# Exit 2 for a result other than pass or fail; jq and append errors propagate.
receipt() {
  local lane=${1:?lane} result=${2:?result} f extra='{}' kv
  shift 2
  case "$result" in pass|fail) ;; *) echo "::error::proof-ledger: receipt result must be pass or fail" >&2; exit 2 ;; esac
  local files=()
  while [ $# -gt 0 ] && [ "$1" != "--" ]; do files+=("$1"); shift; done
  [ "${1:-}" = "--" ] && shift
  if [ "${#files[@]}" -eq 0 ]; then
    echo "::error::proof-ledger: receipt needs at least one file" >&2; exit 2
  fi
  for f in "${files[@]}"; do
    if [ -z "$f" ]; then
      echo "::error::proof-ledger: receipt was given an empty file name" >&2; exit 2
    fi
  done
  for kv in "$@"; do
    extra=$(jq -cS --arg k "${kv%%=*}" --arg v "${kv#*=}" '. + {($k): $v}' <<<"$extra")
  done
  for f in ${files[@]+"${files[@]}"}; do
    jq -cnS --arg lane "$lane" --arg result "$result" --arg file "$f" --argjson extra "$extra" \
      '$extra + {lane: $lane, result: $result, file: $file}' >> "$RECEIPTS"
  done
}

# The source files an ipkg builds: its `modules`, resolved against its
# `sourcedir`, as paths from the repository root. A receipt for a package
# build names every module the build checked.
ipkg_files() {
  local ipkg=${1:?ipkg} dir src
  dir=$(dirname "$ipkg")
  src=$(sed -nE 's/^sourcedir[[:space:]]*=[[:space:]]*"([^"]*)".*/\1/p' "$ipkg")
  awk '/^modules[[:space:]]*=/{on=1; sub(/^modules[[:space:]]*=/, "")}
       on && /^[[:space:]]*$/{exit}
       on && /^[A-Za-z]+[[:space:]]*=/{exit}
       on { gsub(/[,[:space:]]+/, "\n"); printf "%s", $0; print "" }' "$ipkg" \
    | grep -E '^[A-Z][A-Za-z0-9_.]*$' \
    | while IFS= read -r m; do
        realpath --relative-to=. -m "$dir/${src:-.}/${m//.//}.idr"
      done
}

# Derive each row's status in LANES from this run's receipts and require the
# ledger to say exactly that: stronger is an overclaim, weaker a stale
# underclaim, and both fail. A proof lane's passing receipt makes a row
# proven (proven-with-postulates when axioms are listed); a test lane's
# makes it tested-only. Use the last receipt for each lane/file pair. TLC
# state count and depth must match the ledger exactly; theory grades must
# agree with the derived status and counted legs. A missing or failing
# receipt makes the status open. Passing receipts for rows with lane none
# are underclaims; files with no row produce warnings in any selected lane.
# LANES is comma-separated; the optional second argument overrides RECEIPTS.
# Return 1 for missing receipts or disagreements, 0 when only warnings remain.
# Malformed JSON and other jq failures propagate; the ledger is not modified.
derive() {
  local lanes=${1:?comma-separated lanes} file=${2:-$RECEIPTS}
  [ -f "$file" ] || { echo "::error::proof-ledger: no receipts at $file"; return 1; }
  local out
  out=$(jq -rn --arg lanes "$lanes" --slurpfile led "$LEDGER" --slurpfile rec "$file" '
    def rank(s): {"open":0,"argued":1,"tested-only":2,"proven-with-postulates":3,"proven":4}[s];
    def counts: type == "object" and IN(.status; "proven", "proven-with-postulates") and .correspondence == "reconciled";
    def legs_grade: [.legs[]? | select(counts) | .prover] as $p
      | if ($p | index("rocq")) and ($p | index("lean")) then "2ii"
        elif ($p | index("rocq")) or ($p | index("lean")) then "2i" else "3" end;
    ($lanes | split(",")) as $L
    | ($rec | map(select(.lane as $l | $L | index($l)))) as $R
    | ( $led[] | select(.lane as $l | $L | index($l)) | . as $row
        | ([$R[] | select(.lane == $row.lane and .file == $row.file)] | last) as $r
        | (if $r == null or $r.result != "pass" then "open"
           elif IN($row.lane; "idris2", "agda", "agda-neural") then (if ($row.axioms | length) > 0 then "proven-with-postulates" else "proven" end)
           else "tested-only" end) as $d
        | ( if $d != $row.status then
              (if rank($row.status) > rank($d) then "OVERCLAIM" else "UNDERCLAIM" end)
              + "\t\($row.id): the ledger says \($row.status); this run'"'"'s receipt makes it \($d)"
              + (if $r == null then " (no receipt for \($row.file) in lane \($row.lane))"
                 elif $r.result != "pass" then " (\($row.file) failed)" else "" end)
            else empty end ),
          # TLC bounds: the state count and depth the row states, compared
          # exactly with what this run found (a substring match would let
          # 44715 stand for 444715).
          ( if $row.lane == "tlc" and $r != null and $r.result == "pass" then
              ([$row.bounds | capture("(?<n>[0-9]+) distinct states")] | first | .n?) as $n
              | ([$row.bounds | capture("depth (?<d>[0-9]+)")] | first | .d?) as $dep
              | if $n == ($r.distinct_states | tostring) and $dep == ($r.depth | tostring) then empty
                else "OVERCLAIM\t\($row.id): bounds say \"\($row.bounds)\"; this run found \($r.distinct_states) distinct states, depth \($r.depth)" end
            else empty end ),
          # The grade this run supports: the Agda receipt and the legs.
          ( if $row.kind == "theory" then
              (if $d == "proven" or $d == "proven-with-postulates" then ($row | legs_grade) else "ungraded" end) as $g
              | if $row.pwg == $g then empty
                else (if $row.pwg == "ungraded" then "UNDERCLAIM" elif $g == "ungraded" then "OVERCLAIM"
                      elif ({"3":0,"2i":1,"2ii":2,"1":3}[$row.pwg]) > ({"3":0,"2i":1,"2ii":2}[$g]) then "OVERCLAIM" else "UNDERCLAIM" end)
                     + "\t\($row.id): pwg is \($row.pwg); this run'"'"'s receipts and the legs support \(if $g == "ungraded" then "ungraded" else "PWG-" + $g end)" end
            else empty end )
      ),
      # Row identity does not hang on the mutable lane: a file that passes in
      # a lane where no row names it, while a row with no lane does, is an
      # underclaim (a demoted row cannot dodge the gate by leaving its lane).
      ( $R[] | select(.result == "pass") | . as $r
        | [$led[] | select(.file == $r.file)] as $named
        | if ($named | map(select(.lane == $r.lane)) | length) > 0 then empty
          elif ($named | map(select(.lane == "none")) | length) > 0 then
            "UNDERCLAIM\t\($named | map(select(.lane == "none") | "\(.id) (\(.status))") | join(", ")): \($r.file) passes in lane \($r.lane), and the row records no lane"
          elif ($named | length) > 0 then empty
          # A proof file is one obligation, so a proof lane needs a row for
          # every file it checks; a test lane groups fixtures under fewer rows.
          elif IN($r.lane; "idris2", "agda", "agda-neural") then
            "UNRECORDED-PROOF\t\($r.file) is checked in proof lane \($r.lane), and no ledger row names it: add one, or the census undercounts"
          else "UNRECORDED\t\($r.file) checks in lane \($r.lane) and no ledger row names it" end )
  ')
  local bad=0 kind msg
  while IFS=$'\t' read -r kind msg; do
    [ -n "$kind" ] || continue
    case "$kind" in
      UNRECORDED) echo "::warning::proof-ledger: $msg" ;;
      UNRECORDED-PROOF) echo "::error::proof-ledger: $msg"; bad=$((bad + 1)) ;;
      *) echo "::error::proof-ledger: $kind $msg"; bad=$((bad + 1)) ;;
    esac
  done <<<"$out"
  local rows
  rows=$(jq -r --arg lanes "$lanes" 'select(.lane as $l | $lanes | split(",") | index($l)) | .id' "$LEDGER" | wc -l)
  if [ "$bad" -gt 0 ]; then
    echo "proof-ledger: derive ($lanes): $bad row(s) disagree with this run's receipts"
    return 1
  fi
  echo "proof-ledger: derive ($lanes): all $rows row(s) agree with this run's receipts"
}

# Every census a claim document quotes ("N proven of M; ...") must be the
# ledger's census: README's proof count is derived from the ledger, never
# typed in (README-EXPLAINME section 5, rule 2). Lines are joined first, so a
# census wrapped across lines is still read whole. Each document named must
# exist and quote at least one census: a renamed file or a census reworded
# out of the pattern would otherwise pass unread.
CLAIM_DOCS="${PROOF_CLAIM_DOCS:-README.adoc AFFIRMATION.adoc EXPLAINME.adoc}"
claims() {
  local want doc found fails=0 seen=0 c here
  want=$(census | sed 's/ Theory rows:.*//')
  for doc in $CLAIM_DOCS; do
    if [ ! -f "$doc" ]; then
      echo "::error::proof-ledger: claim document $doc does not exist"; fails=$((fails + 1)); continue
    fi
    found=$(tr '\n' ' ' < "$doc" | tr -s ' ' | grep -oE '[0-9]+ proven of [0-9]+(; [0-9]+ proven-with-postulates, [0-9]+ tested-only, [0-9]+ argued, [0-9]+ open\.?)?' || true)
    here=0
    while IFS= read -r c; do
      [ -n "$c" ] || continue
      seen=$((seen + 1)); here=$((here + 1))
      [ "${c%.}." = "$want" ] && continue
      echo "::error::proof-ledger: $doc quotes the census '$c'; the ledger's is '$want'"
      fails=$((fails + 1))
    done <<<"$found"
    if [ "$here" -eq 0 ]; then
      echo "::error::proof-ledger: $doc quotes no census ('N proven of M; ...'); a claim document states the ledger's"; fails=$((fails + 1))
    fi
  done
  if [ "$fails" -gt 0 ]; then return 1; fi
  echo "proof-ledger: $seen quoted census(es) agree with the ledger"
}

# Exactly one BEGIN and one END marker, BEGIN first: a second block (a bad
# merge, a hand copy) would publish two tables while the first one passed.
markers_ok() {
  local b e
  b=$(grep -cxF -- "$BEGIN_MARK" "$DOC" || true)
  e=$(grep -cxF -- "$END_MARK" "$DOC" || true)
  [ "$b" = 1 ] && [ "$e" = 1 ] || return 1
  [ "$(grep -nxF -- "$BEGIN_MARK" "$DOC" | cut -d: -f1)" -lt "$(grep -nxF -- "$END_MARK" "$DOC" | cut -d: -f1)" ]
}

# Print the document from its first BEGIN marker through its first END
# marker, inclusive. Call markers_ok first to verify the marker pair.
doc_block() {
  awk -v b="$BEGIN_MARK" -v e="$END_MARK" '$0 == b { on = 1 } on { print } $0 == e { exit }' "$DOC"
}

case "${1:-}" in
  check) need_ledger; check ;;
  claims) need_ledger; claims ;;
  receipt) shift; receipt "$@" ;;
  derive) need_ledger; derive "${2:-}" "${3:-}" ;;
  ipkg-files) ipkg_files "${2:-}" ;;
  render)
    need_ledger
    case "${2:-}" in
      "") render ;;
      --check)
        [ -f "$DOC" ] || { echo "::error::proof-ledger: $DOC not found"; exit 2; }
        if ! markers_ok; then
          echo "::error::proof-ledger: $DOC lacks the generated-block markers, holds more than one pair, or has them out of order; it needs exactly one pair (render --write needs them too)"; exit 2
        fi
        if ! diff -u <(doc_block) <(render); then
          echo "::error::proof-ledger: the Proof Ledger block in $DOC is not the rendering of $LEDGER; run scripts/proof-ledger.sh render --write"
          exit 1
        fi
        echo "proof-ledger: $DOC block is current" ;;
      --write)
        [ -f "$DOC" ] || { echo "::error::proof-ledger: $DOC not found"; exit 2; }
        if ! markers_ok; then
          echo "::error::proof-ledger: $DOC lacks the generated-block markers, holds more than one pair, or has them out of order; it needs exactly one pair"; exit 2
        fi
        tmp=$(mktemp); blk=$(mktemp)
        render > "$blk"
        # The block is read from a file, not passed with -v: awk would
        # process backslash escapes in a -v value.
        awk -v b="$BEGIN_MARK" -v e="$END_MARK" '
          NR == FNR { block = block $0 "\n"; next }
          $0 == b { printf "%s", block; skip = 1; next }
          $0 == e { skip = 0; next }
          !skip { print }' "$blk" "$DOC" > "$tmp"
        cat "$tmp" > "$DOC"; rm -f "$tmp" "$blk"
        echo "proof-ledger: wrote the block into $DOC" ;;
      *) echo "usage: $0 render [--check|--write]" >&2; exit 2 ;;
    esac ;;
  *) echo "usage: $0 check | claims | receipt LANE pass|fail FILE... [-- k=v...] | derive LANES [RECEIPTS] | render [--check|--write]" >&2; exit 2 ;;
esac
