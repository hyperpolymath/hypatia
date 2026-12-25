#!/usr/bin/env bash
# SPDX-License-Identifier: MPL-2.0
# Write the K2 fields of the evidence file from the E5 receipt and the dispatch
# record, so that nobody types them. The rule is that of NS-04
# (docs/operations/nesy-reinforcement/NS-04-e5-preregistration.adoc):
#
#   measured_receipt                  E5 passes on outcomes of production dispatch, or on
#                                     the weekly live test (NS-08; owner's ruling of
#                                     2026-12-25)
#   neural_output_changes_decisions   the same, and a network changed a dispatch
#                                     tier, with its cause on record, in each of
#                                     the last 4 weeks
#
# A pass on a replay of past findings (`sandbox_replay`) is a provisional reading. It is reported under
# `provisional_k2`, which the checker does not read, and sets neither field.
# Every other field of the evidence file is copied unchanged.
#
# Usage: evidence_from_receipt.sh --receipt FILE --evidence FILE --out FILE
#          --as-of YYYY-MM-DD [--dispatch-dir DIR]
set -euo pipefail

receipt="" evidence="" out="" as_of="" dispatch=""
while [ $# -gt 0 ]; do
  case "$1" in
    --receipt) receipt=$2; shift 2 ;;
    --evidence) evidence=$2; shift 2 ;;
    --out) out=$2; shift 2 ;;
    --as-of) as_of=$2; shift 2 ;;
    --dispatch-dir) dispatch=$2; shift 2 ;;
    *) echo "unknown argument: $1" >&2; exit 2 ;;
  esac
done
for name in receipt evidence out as_of; do
  [ -n "${!name}" ] || { echo "missing --${name//_/-}" >&2; exit 2; }
done
command -v jq >/dev/null 2>&1 || { echo "jq is required" >&2; exit 2; }
as_of_seconds=$(date -u -d "$as_of" +%s) || exit 2
digest=$(sha256sum "$receipt" | cut -d' ' -f1)

# The changes that a network made to a dispatch tier: the cause names the outcome
# head, and the strategy moved. Archived manifests only: pending.jsonl is a copy.
shopt -s nullglob
manifests=()
[ -z "$dispatch" ] || manifests=("$dispatch"/dispatch-*.jsonl)
changes='[]'
if [ ${#manifests[@]} -gt 0 ]; then
  changes=$(jq -c 'select((.neural_decision.cause // "") | startswith("fix_outcome_"))
                   | select(.neural_decision.from != .neural_decision.to)
                   | .timestamp[0:19] + "Z" | fromdateiso8601' "${manifests[@]}" | jq -s .)
fi

jq -S --indent 1 -n \
  --slurpfile r "$receipt" --slurpfile e "$evidence" \
  --argjson changes "$changes" --argjson now "$as_of_seconds" \
  --arg digest "$digest" --arg as_of "$as_of" '
  $r[0] as $r | $e[0] as $e
  | if ($r | (.experiment == "E5") and (.pass | type == "boolean") and (.basis | type == "string"))
    then . else error("not an E5 receipt") end
  | [range(0; 4) as $w
     | [$changes[] | select(. < $now - $w * 604800 and . >= $now - ($w + 1) * 604800)] | length]
    as $weeks
  | ($r.pass and ($r.basis | IN("production", "live_weekly"))) as $measured
  | $e + {
      measured_receipt:
        (if $measured
         then "E5 \($as_of): precision \($r.arms.N.precision) with the network, \($r.arms.S0.precision) without, n=\($r.held_out.rows); receipt sha256 \($digest)"
         else null end),
      neural_output_changes_decisions: ($measured and ($weeks | all(. > 0))),
      provisional_k2: {
        as_of: $as_of,
        basis: $r.basis,
        e5_pass: $r.pass,
        failed_rules: [$r.rules | to_entries[] | select(.value | not) | .key],
        plan_rule_alone: $r.plan_rule_alone,
        precision_with_network: $r.arms.N.precision,
        precision_without: $r.arms.S0.precision,
        receipt_sha256: $digest,
        tier_changes_by_network_last_4_weeks: $weeks
      }
    }' > "$out.tmp"
mv "$out.tmp" "$out"
