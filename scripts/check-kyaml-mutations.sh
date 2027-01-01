#!/usr/bin/env bash
# SPDX-License-Identifier: MPL-2.0
# Exercise the YAML 1.2 printable character boundaries on a disposable copy.
# The shared runner counts any failing command as a kill. Require an exact
# assertion from our independent ExUnit oracle for every claimed kill.
set -euo pipefail

if [[ ${1:-} == --probe ]]; then
  # The runner reads the mutation list on stdin. Do not let the BEAM
  # consume the remaining rows when starting the probe.
  exec </dev/null
  work=$2
  log="$work/probe.log"
  if elixir -r "$work/kyaml.ex" -e 'ExUnit.start(seed: 0); Code.require_file("test/kyaml_spec_mutation_test.exs")' >"$log" 2>&1; then
    grep -Eq '^2 tests, 0 failures$' "$log" || exit 2
    echo clean >>"$work/observations"
    exit 0
  fi
  grep -Eq '^2 tests, 1 failure$' "$log" || exit 2
  grep -oE 'accepted U\+(1F|7F|80|9F) in ' "$log" >>"$work/observations" || exit 2
  exit 1
fi

kit=${1:?supply the pinned proven-tests-and-benches kit/lib/mutate.sh}
work=$(mktemp -d)
trap 'rm -rf -- "$work"' EXIT
cp lib/hypatia/kyaml.ex "$work/kyaml.ex"
cat >"$work/mutations" <<'MUTATIONS'
s/c < 0x20 and c not in/c < 0x1F and c not in/
s/c == 0x7F/c == 0x1F/
s/c >= 0x80/c > 0x80/
s/c <= 0x9F/c < 0x9F/
MUTATIONS

# Reject skipped expressions, tool errors and failures of unrelated tests.
# A successful baseline must precede all four distinct boundary failures.
printf '%s\n' clean 'accepted U+1F in ' 'accepted U+7F in ' 'accepted U+80 in ' 'accepted U+9F in ' >"$work/expected"
if ! bash "$kit" --target "$work/kyaml.ex" --mutations "$work/mutations" --min-score 100 \
    -- bash "$0" --probe "$work" ||
   ! diff -u "$work/expected" "$work/observations"; then
  if [[ -f $work/probe.log ]]; then cat "$work/probe.log" >&2; fi
  exit 1
fi
cmp lib/hypatia/kyaml.ex "$work/kyaml.ex"
echo 'KYAML oracle rejected U+001F, U+007F, U+0080 and U+009F mutations.'
