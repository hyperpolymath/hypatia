#!/usr/bin/env bash
# SPDX-License-Identifier: MPL-2.0
# Objective Kautz-type checker. Fail-closed: a type is awarded only when
# observable evidence (code probes + a measured receipt) satisfies every
# discriminant for that type. Architecture alone earns no operational type.
#
# Discriminants (Kautz 2022 types, estate rungs K0-K6 in the ultraplan):
#   none : symbolic-only, neural-only, or neither -> not neurosymbolic
#   K0   : symbolic checks enforced (estate rung; not a Kautz type)
#   1    : symbolic in/out, all processing neural (LLM in the loop, no solver)
#   2    : Symbolic[Neuro] symbolic owns loop, calls neural; neural output
#          measurably changes decisions on true outcomes (receipt required)
#   3    : Neuro|Symbolic neural front-end emits symbolic IR an exact
#          reasoner consumes and sometimes refuses (receipt required)
#   4    : Neuro:Symbolic->Neuro symbolic generates training data, rules
#          compiled away; or inverse distillation into rules with provenance
#   5    : Neuro_Symbolic logic in network structure/loss; ablation receipt
#   6    : Neuro[Symbolic] learned invocation policy for exact reasoning;
#          ablation-to-fixed-rule receipt must show learned policy wins
#
# Shell + jq port of the former kautz_level_check.py (Python is banned
# estate-wide; that file was the sole unfiltered finding failing both the
# governance baseline and language-policy gates). Behaviour, output shape,
# reason strings and badge are preserved; fixtures/ pin them.
set -euo pipefail

evidence="" scan="" badge="" out=""
while [ $# -gt 0 ]; do
  case "$1" in
    --evidence) evidence="$2"; shift 2 ;;
    --scan) scan="$2"; shift 2 ;;
    --badge) badge="$2"; shift 2 ;;
    --out) out="$2"; shift 2 ;;
    *) echo "unknown argument: $1" >&2; exit 2 ;;
  esac
done

command -v jq >/dev/null 2>&1 || { echo "jq is required" >&2; exit 2; }

ev='{}'
[ -n "$evidence" ] && ev=$(cat "$evidence")

if [ -n "$scan" ]; then
  # Code probes: which files mention each capability. Evidence only;
  # classification never awards a type from probe hits alone.
  probe() {
    local pat="$1"
    (cd "$scan" && grep -rilE --include='*.ex' --include='*.exs' \
      --include='*.rs' --include='*.adoc' --include='*.md' \
      --include='*.json' --include='*.idr' --include='*.agda' \
      --include='*.py' \
      -e "$pat" . 2>/dev/null | sed 's|^\./||' | sort | jq -R . | jq -s .)
  }
  hits=$(jq -n \
    --argjson symbolic "$(probe '(defrule|rules/|kanren|prolog|solver|reasoner|DispatchGuard)')" \
    --argjson neural "$(probe '(neural|network|model|embedding|transformer|MoE|RBF|VAE)')" \
    --argjson neural_call_from_symbolic "$(probe 'enhance_with_neural|call.*model|neural.*demote')" \
    --argjson ir_emission "$(probe '(emit|propose).*(IR|taint spec|kanren fact|Trope IR)')" \
    --argjson training_data_from_symbolic "$(probe '(generate|synthesi[sz]e).*training data|distil.*into.*rules')" \
    --argjson logic_in_loss "$(probe '(logic|invariant).*(loss|constraint term)|LTN|DeepProbLog')" \
    --argjson learned_invocation "$(probe 'learned.*(invocation|policy).*(reasoner|kanren|prover)')" \
    '{symbolic:$symbolic, neural:$neural,
      neural_call_from_symbolic:$neural_call_from_symbolic,
      ir_emission:$ir_emission,
      training_data_from_symbolic:$training_data_from_symbolic,
      logic_in_loss:$logic_in_loss,
      learned_invocation:$learned_invocation}')
  ev=$(printf '%s' "$ev" | jq --argjson hits "$hits" '. + {_scan_hits: $hits}')
fi

result=$(printf '%s' "$ev" | jq '
  def truthy(k): .[k] as $v | $v != null and $v != false and $v != 0 and $v != "" and $v != [] and $v != {};
  . as $ev
  | (if ($ev | truthy("neural_present")) and ($ev | truthy("neural_all_processing"))
        and ($ev | truthy("symbols_in_out")) and (($ev | truthy("symbolic_enforced")) | not)
     then {level: "1", reasons: ["symbols in/out, all processing neural; no symbolic solver"]}
     elif (($ev | truthy("symbolic_enforced")) and ($ev | truthy("neural_present"))) | not
     then {level: "none",
           reasons: ["not neurosymbolic: symbolic=\($ev | truthy("symbolic_enforced")) neural=\($ev | truthy("neural_present"))"]}
     else
       ([[6, ["learned_invocation_policy","exact_reasoner_present"], "ablation_receipt"],
         [5, ["logic_in_structure_or_loss"], "ablation_receipt"],
         [4, ["symbolic_generates_training_or_distils_rules"], "provenance_receipt"],
         [3, ["neural_emits_symbolic_ir","exact_reasoner_consumes_ir","reasoner_refuses_sometimes"], "measured_receipt"],
         [2, ["symbolic_owns_loop","neural_called_as_subroutine","neural_output_changes_decisions"], "measured_receipt"],
         [1, ["neural_all_processing","symbols_in_out"], null]]
        | map(. as [$level, $keys, $receipt]
              | {level: $level,
                 missing: ([$keys[] | . as $k | select(($ev | truthy($k)) | not)]
                           + (if $receipt != null and (($ev | truthy($receipt)) | not)
                              then [$receipt] else [] end))})
        | . as $checks
        | ([$checks[] | select(.missing | length == 0)] | first) as $won
        | if $won != null
          then {level: ($won.level | tostring),
                reasons: ["all discriminants+receipt for \($won.level) present"]}
          else {level: (if ($ev | truthy("k0_complete")) then "K0" else "K0-partial" end),
                reasons: ([$checks[] | "not \(.level): missing \(.missing | join(", "))"]
                          + ["symbolic enforced; no Kautz type operationally evidenced"])}
          end)
     end)
  | {level: .level, reasons: .reasons, evidence: $ev}')

printf '%s\n' "$result"
[ -n "$out" ] && printf '%s\n' "$result" > "$out"

if [ -n "$badge" ]; then
  level=$(printf '%s' "$result" | jq -r .level)
  text="Kautz $level"
  w=$((70 + ${#text} * 7))
  case "$level" in
    none) colour="#9f9f9f" ;;
    *partial*) colour="#df7d00" ;;
    *) colour="#4c1" ;;
  esac
  printf '<svg xmlns="http://www.w3.org/2000/svg" width="%s" height="20" role="img" aria-label="Kautz level: %s"><rect width="70" height="20" fill="#555"/><rect x="70" width="%s" height="20" fill="%s"/><text x="35" y="14" fill="#fff" font-family="Verdana" font-size="11" text-anchor="middle">Kautz</text><text x="%s" y="14" fill="#fff" font-family="Verdana" font-size="11" text-anchor="middle">%s</text></svg>\n' \
    "$w" "$text" "$((w - 70))" "$colour" "$((70 + (w - 70) / 2))" "$level" > "$badge"
fi
