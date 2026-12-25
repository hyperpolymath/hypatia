#!/usr/bin/env bash
# SPDX-License-Identifier: MPL-2.0
# One week of the live test of the K2 rung (NS-08): collect what the test
# repositories hold today, on throwaway copies without network, and write the
# decisions of the fixed network. Nothing is pushed and no repository is changed.
#
# Usage: live-k2-week.sh --fleet DIR --scanner FILE --ledger FILE --out DIR
#          [--repos FILE] [--date YYYY-MM-DD] [--jobs N]
# Writes OUT/new.jsonl (new ledger rows) and OUT/run.json (counts of the run), and
# OUT/receipt.json in the first week in which the ledger may be read.
# The collector needs `unshare -n`, which needs root on most hosts.
set -euo pipefail

fleet="" scanner="" ledger="" out="" jobs=4
repos=data/verisim/live/repositories.txt
date=$(date -u +%F)
while [[ $# -gt 0 ]]; do
  case "$1" in
    --fleet) fleet=$2; shift 2 ;;
    --scanner) scanner=$2; shift 2 ;;
    --ledger) ledger=$2; shift 2 ;;
    --out) out=$2; shift 2 ;;
    --repos) repos=$2; shift 2 ;;
    --date) date=$2; shift 2 ;;
    --jobs) jobs=$2; shift 2 ;;
    *) echo "unknown argument: $1" >&2; exit 2 ;;
  esac
done
for name in fleet scanner ledger out; do
  [[ -n "${!name}" ]] || { echo "missing --$name" >&2; exit 2; }
done
mkdir -p "$out"
rm -f "$out/receipt.json"

mix hypatia.replay_outcomes --repos "$repos" --fleet "$fleet" --scanner "$scanner" \
  --whole-tree --ported fix-workflow-tmp.sh --jobs "$jobs" \
  --out "$out/collected.jsonl" --meta "$out/meta.jsonl"
touch "$out/collected.jsonl"

# A repository that could not be collected is named in the record of the run. When
# one in five fails, something is wrong with the run and not with a repository.
total=$(wc -l <"$out/meta.jsonl")
failed=$(jq -r 'select(.error) | .repo' "$out/meta.jsonl" | wc -l)
if ((failed * 5 > total)); then
  echo "$failed of $total repositories could not be collected" >&2
  jq -r 'select(.error) | "\(.repo): \(.error[0:160])"' "$out/meta.jsonl" | head -20 >&2
  exit 1
fi

mix hypatia.live_test --collected "$out/collected.jsonl" --ledger "$ledger" \
  --date "$date" --out "$out/new.jsonl" --receipt "$out/receipt.json"

jq -s -c --arg date "$date" --arg commit "$(git rev-parse HEAD)" \
  --arg rows "$(wc -l <"$out/new.jsonl")" \
  '{date: $date, hypatia: $commit, repositories: length, new_rows: ($rows | tonumber),
    not_collected: [.[] | select(.error) | .repo]}' "$out/meta.jsonl" >"$out/run.json"
cat "$out/run.json"
