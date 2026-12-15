<!-- SPDX-License-Identifier: CC-BY-SA-4.0 -->
# Neural Workspace

Hypatia's neural layer is a blackboard of distinct subsystems — a neural
workspace — not a pipeline, and not a black box: everything is visible.
An **identity precheck** resolves estate/repository/finding identity in
VeriSim before interpretation (report-only if unresolved). **VAE/TAE sit
at import** as an exclusive-or pair with a raw **bypass** when no encoding
firmly fits. Inside, **VeriSim is the central matrix hub**, **MoE is the
integration point**, **RBF+GNN are deeply embedded** structures connecting
to MoE, **ESN/LSM underpin** state-change moderation, and **trust is an
exit point**. No series chain, no Chinese whispers. Neural advice can only
**demote**; the symbolic gate decides what may act, FleetDispatcher's
Kin.Gate review sits on the fleet side outside the blackboard, and
verified E0 outcomes re-enter as receipts. Small real cases shaping the
schema/types/tropes/salience: `docs/architecture/consonance-cases.adoc`.

The analogy that may prompt psychologists is Alan Baddeley's central
executive: distinct subsystems coordinated through one workspace. It is an
analogy, not an identity claim about Hypatia or about cognition.

This page gives, for each network, why it exists and what each of the four
audiences should take from it: **Users**, **Platform Maintainers**,
**Developers** and **Theorists**. Weight status is stated honestly: a
placeholder network evidences nothing and carries zero weight until it earns
weight by ablation on E0-verified outcomes with a lift receipt.

## RBF — novelty / similarity

- **Why:** tells "seen this before" from "genuinely new", so novelty can force
  control/report-only instead of confident automation.
- **Users:** a novel finding being held for review is this network working,
  not Hypatia failing.
- **Platform Maintainers:** watch its trained/untrained state; cold RBF means
  novelty gating is conservative by design.
- **Developers:** reads the finding vector, writes novelty to the bus; GNN
  reads that novelty (one of only two real inter-network reads today).
- **Theorists:** similarity in a feature space is not sameness of cause;
  novelty is a routing signal, never a verdict.

## Trust (PageRank) — exit point, routing preference

- **Why:** qualified past outcomes say which bots, recipes and repositories
  have earned trust. Trust sits at the **exit**, governing action, not at
  import where it would merely filter inputs by reputation.
- **Users:** trust affects who gets asked first, never whether a fix is true.
- **Platform Maintainers:** trust scores are only as honest as the outcome
  log feeding them; synthetic successes poison them.
- **Developers:** writes a trust result that nothing reads in-round today;
  MoE does not consume it despite older comments. No confidence weight.
- **Theorists:** PageRank over a trust graph measures position, not virtue;
  keep it a preference, never a promotion.

## MoE — domain experts

- **Why:** different finding domains need different expertise; a
  mixture-of-experts routes to the relevant specialists instead of averaging
  everything into one model.
- **Users:** domain confidence explains *which kind* of problem Hypatia thinks
  it is looking at.
- **Platform Maintainers:** trained incrementally on recorded outcomes; check
  outcome quality before trusting its confidence.
- **Developers:** writes domain confidence; ESN reads it (the other real
  inter-network read). Confidence can only lower recipe confidence via `min`.
- **Theorists:** gating is a claim about relevance, not correctness; expert
  agreement is not independent evidence if experts share training data.

## ESN — echo-state reservoir, confidence trajectory

- **Why:** reservoirs are good at temporal shape; ESN forecasts where
  confidence is heading and flags drift before it becomes failure.
- **Users:** a drift warning means "this recipe's behaviour is changing",
  not "this finding is wrong".
- **Platform Maintainers:** advisory ceiling caps strategy at review; it can
  slow automation down, never speed it past the gate.
- **Developers:** consumes the MoE confidence scalar from the bus; weight
  only when trained.
- **Theorists:** a reservoir's memory is fading and echoic by design — apt
  for trajectory, wrong for archival truth, which belongs in VeriSim.

## LSM — liquid-state reservoir, temporal anomaly

- **Why:** event-stream timing carries information static features miss;
  LSM is meant to spot temporal anomalies in finding streams.
- **Users:** today it evidences nothing; do not read meaning into its score.
- **Platform Maintainers:** readout training exists but the coordinator does
  not call it, so it is likely perpetually untrained — report it as such.
- **Developers:** writes a temporal result, reads nothing; wire training on
  E0-verified outcomes with a held-out precision receipt, or retire it.
- **Theorists:** liquid-state computation separates state from readout; an
  untrained readout over a rich state is still an untrained claim.

## GNN — graph structure (placeholder, zero weight)

- **Why (proposed):** findings, agents and repositories form a graph;
  clustering and centrality could show structural, not just local, risk.
- **Users:** placeholder — no user-facing meaning yet.
- **Platform Maintainers:** counted in "networks consulted" despite being a
  placeholder; truth-in-counting is tracked under issue #1275.
- **Developers:** reads agent identity and RBF novelty, returns cluster 0
  and fixed interaction strength; embeddings are never trained.
- **Theorists:** graph structure is a hypothesis about relation, not a
  discovered relation; it must earn weight against RBF novelty alone.

## VAE — import route, soft/statistical clusters (placeholder, zero weight)

- **Why (proposed):** a variational autoencoder could give smooth,
  probabilistic cluster structure over interpretations.
- **Users:** placeholder returning an all-zero latent — evidences nothing.
- **Platform Maintainers:** keep it labelled zero weight until ablation.
- **Developers:** one half of an exclusive-or pair with TAE (below); never
  chained into TAE, never split-and-remerged with it.
- **Theorists:** a smooth latent space can blur exactly the fine structure
  that matters; reconstruction is not understanding.

## TAE — import route, topology-preserving clusters (proposed, zero weight)

A third import route, **bypass**, carries the raw finding unencoded when
the router cannot firmly distinguish VAE from TAE; the choice is logged.

- **Why (proposed):** if interpretation clusters have manifold or loop
  structure, a topological autoencoder could preserve shape a VAE blurs.
- **Users:** proposed, not running; no user-facing meaning yet.
- **Platform Maintainers:** it must earn the slot by ablation against a real
  VAE, RBF novelty and GNN clustering, with a topology-preservation metric.
- **Developers:** exclusive-or with VAE per interpretation task, chosen by
  the secondary router under separate neurosymbolic routing rules; the
  choice is logged with provenance and routing never authorises repair or
  thinking work.
- **Theorists:** topology preservation is a falsifiable claim only with a
  stated metric and negative controls; otherwise it is a name, not a result.

## Sequence — choreography (heuristic, unfed)

- **Why (intended):** order matters — which decision followed which could
  predict the next step in a remediation choreography.
- **Users:** today it always answers "unknown"; that honesty is the feature.
- **Platform Maintainers:** its observation buffer is never fed in
  production; wire it or retire it, do not let it count as consulted.
- **Developers:** heuristic last-decision predictor, zero weight, no reader.
- **Theorists:** sequence prediction without a fed sequence is theatre;
  removing theatre is the programme, not an embarrassment.

## ProverRecommender — prover choice (outside the coordinator, unqueried)

- **Why:** proof attempts succeed at different rates per prover; recommending
  the prover most likely to close a goal saves real compute.
- **Users:** no effect on findings today; it is trained but never queried.
- **Platform Maintainers:** retraining runs on VeriSimDB proof attempts;
  check that store's identity/provenance before wiring recommendations in.
- **Developers:** sits outside the coordinator and off the blackboard; any
  future use goes behind symbolic eligibility, with recommendation-versus-
  outcome logging and measured lift.
- **Theorists:** a recommender trained on past attempts encodes past
  selection bias; lift must be measured against the policy it replaces.

## VeriSim — central integration and identity hub (not a network)

Canonical identities for repositories, patterns, recipes, findings and
events, and the provenance receipts tying them together, belong in VeriSim:
today the `verisim-data` flat-file store read through VCL, `verisim-api`
when deployed. The symbolic gate consults the hub before dispatch and fails
closed to report-only when identity or provenance does not resolve. Neural
advice may lower confidence; it may never mint, merge or rename an identity.

## A blackboard, not a black box

Every neural entry must be inspectable, attributable and retractable: which
network wrote it, in which round, about which finding identity, with what
support, and whether it carried weight. Entry management belongs in VCL, the
VeriSim Consonance Language in its VCL-UT (Usage-Tracked) typed form — propositions and
epistemic requests (`DECLARE`, `ASSERT`, `RETRACT`, `INSPECT`, `VERIFY`,
`MERGE` / `SPLIT` / `NORMALISE`) to a consonance engine, with a typed entry
grammar (entry type, network, round, finding identity, support set, weight:
zero / advisory / demote-only). This is design, not yet the running ETS
blackboard, whose entries are source-qualified but untyped. An entry whose
identity, support or provenance does not resolve in VeriSim is not consonant
and must not reach the symbolic gate as advice. Retracting a support
retracts exactly the entries and verdicts that depended on it.

- **Users:** you can ask why Hypatia held or demoted a finding and get named
  entries, not a score.
- **Platform Maintainers:** consonance failures are data-integrity alarms,
  not model opinions; treat them as such.
- **Developers:** no ad-hoc map writes as a management interface; typed VCL
  statements, or it does not ship.
- **Theorists:** consonance is cross-modal agreement made checkable; a
  blackboard earns trust by legibility, not by accuracy claims alone.

The consonance database ERD (Identity, Finding, Pattern, Recipe, Network,
NeuralEntry, Support, RoutingChoice, GateVerdict, Dispatch, OutcomeReceipt)
is in the README's level-0/level-1 DFD section.

Critical assessment: `docs/architecture/vcl-ut-consonance-critical-check.adoc` in the main repo.
