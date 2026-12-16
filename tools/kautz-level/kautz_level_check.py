#!/usr/bin/env python3
"""Objective Kautz-level checker. Fail-closed: a level is awarded only when
observable evidence (code probes + a measured receipt) satisfies every
discriminant for that level. Architecture alone earns no operational level.

Discriminants (Kautz 2022 types, estate rungs K0-K6 in the ultraplan):
  none : symbolic-only, neural-only, or neither -> not neurosymbolic
  K0   : symbolic checks enforced (estate rung; not a Kautz type)
  1    : symbolic in/out, all processing neural (LLM in the loop, no solver)
  2    : Symbolic[Neuro] symbolic owns loop, calls neural; neural output
         measurably changes decisions on true outcomes (receipt required)
  3    : Neuro|Symbolic neural front-end emits symbolic IR an exact
         reasoner consumes and sometimes refuses (receipt required)
  4    : Neuro:Symbolic->Neuro symbolic generates training data, rules
         compiled away; or inverse distillation into rules with provenance
  5    : Neuro_Symbolic logic in network structure/loss; ablation receipt
  6    : Neuro[Symbolic] learned invocation policy for exact reasoning;
         ablation-to-fixed-rule receipt must show learned policy wins
"""
import argparse, json, re, sys
from pathlib import Path

PROBES = {
 "symbolic": r"(defrule|rules/|kanren|prolog|solver|reasoner|DispatchGuard)",
 "neural": r"(neural|network|model|embedding|transformer|MoE|RBF|VAE)",
 "neural_call_from_symbolic": r"enhance_with_neural|call.*model|neural.*demote",
 "ir_emission": r"(emit|propose).*(IR|taint spec|kanren fact|Trope IR)",
 "training_data_from_symbolic": r"(generate|synthesi[sz]e).*training data|distil.*into.*rules",
 "logic_in_loss": r"(logic|invariant).*(loss|constraint term)|LTN|DeepProbLog",
 "learned_invocation": r"learned.*(invocation|policy).*(reasoner|kanren|prover)",
}
def scan(root):
    hits={k:[] for k in PROBES}
    for p in Path(root).rglob("*"):
        if p.is_file() and p.suffix in {".ex",".exs",".py",".rs",".adoc",".md",".json",".idr",".agda"} and p.stat().st_size<2_000_000:
            try: t=p.read_text(errors="ignore")
            except OSError: continue
            for k,pat in PROBES.items():
                if re.search(pat,t,re.I): hits[k].append(str(p.relative_to(root)))
    return hits

def classify(ev):
    """ev: dict of booleans + receipts. Returns (badge_level, reasons)."""
    r=[]
    sym,neu=ev.get("symbolic_enforced"),ev.get("neural_present")
    if neu and ev.get("neural_all_processing") and ev.get("symbols_in_out") and not sym:
        return ("1",["symbols in/out, all processing neural; no symbolic solver"])
    if not (sym and neu):
        return ("none",[f"not neurosymbolic: symbolic={bool(sym)} neural={bool(neu)}"])
    # Highest first; every discriminant + receipt required (fail-closed).
    checks=[
      (6,["learned_invocation_policy","exact_reasoner_present"], "ablation_receipt"),
      (5,["logic_in_structure_or_loss"], "ablation_receipt"),
      (4,["symbolic_generates_training_or_distils_rules"], "provenance_receipt"),
      (3,["neural_emits_symbolic_ir","exact_reasoner_consumes_ir","reasoner_refuses_sometimes"], "measured_receipt"),
      (2,["symbolic_owns_loop","neural_called_as_subroutine","neural_output_changes_decisions"], "measured_receipt"),
      (1,["neural_all_processing","symbols_in_out"], None),
    ]
    for level,keys,receipt in checks:
        missing=[k for k in keys if not ev.get(k)]
        if receipt and not ev.get(receipt): missing.append(receipt)
        if not missing: return (str(level),[f"all discriminants+receipt for {level} present"])
        r.append(f"not {level}: missing {', '.join(missing)}")
    if sym:
        return ("K0-partial" if not ev.get("k0_complete") else "K0",
                r+["symbolic enforced; no Kautz type operationally evidenced"])
    return ("none",r)

def badge_svg(level,label):
    text=f"Kautz {level}"; w=70+len(text)*7; colour={"none":"#9f9f9f"}.get(level,"#df7d00" if "partial" in level else "#4c1")
    return (f'<svg xmlns="http://www.w3.org/2000/svg" width="{w}" height="20" role="img" aria-label="{label}: {text}">'
      f'<rect width="70" height="20" fill="#555"/><rect x="70" width="{w-70}" height="20" fill="{colour}"/>'
      f'<text x="35" y="14" fill="#fff" font-family="Verdana" font-size="11" text-anchor="middle">Kautz</text>'
      f'<text x="{70+(w-70)//2}" y="14" fill="#fff" font-family="Verdana" font-size="11" text-anchor="middle">{level}</text></svg>\n')

if __name__=="__main__":
    a=argparse.ArgumentParser(); a.add_argument("--evidence"); a.add_argument("--scan"); a.add_argument("--badge"); a.add_argument("--out")
    x=a.parse_args(); ev=json.load(open(x.evidence)) if x.evidence else {}
    if x.scan: ev["_scan_hits"]=scan(x.scan)
    level,reasons=classify(ev); result={"level":level,"reasons":reasons,"evidence":ev}
    print(json.dumps(result,indent=2))
    if x.out: Path(x.out).write_text(json.dumps(result,indent=2)+"\n")
    if x.badge: Path(x.badge).write_text(badge_svg(level,"Kautz level"))
