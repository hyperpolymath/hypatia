-- SPDX-License-Identifier: MPL-2.0
-- Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
--
-- POSITIVE CONTROL (E0-07).  The counterpart of
-- tests/reject/ThresholdSurvivorAfterWithdrawal.idr and
-- tests/reject/WeakeningWithdrawal.idr: joining a second reason
-- strengthens a withdrawal, propagation carries it along rests-on
-- edges to the least fixed point, a threshold finding citing the
-- withdrawn row falls, and an any-claim finding survives through
-- its other support.  test/decision_evidence_graph_test.exs runs
-- the same cases through the runtime mirror.

module PropagationJoinsAndThresholdFalls

import Hypatia.ABI.DecisionEvidenceGraph

%default total
%unbound_implicits off

duplicateOnly : Element
duplicateOnly = MkElement (MkGrounds False False True False) RowScope

supersededOnly : Element
supersededOnly = MkElement (MkGrounds False False False True) RowScope

bothGrounds : Element
bothGrounds = MkElement (MkGrounds False False True True) RowScope

-- Join strengthens: two reasons combine, neither is dropped.
joinStrengthens : joinElement duplicateOnly supersededOnly = bothGrounds
joinStrengthens = Refl

-- Joining the weaker reason again changes nothing (no un-join).
joinAbsorbsWeaker : joinElement bothGrounds duplicateOnly = bothGrounds
joinAbsorbsWeaker = Refl

rowOne : Node
rowOne = MkNode 1 OutcomeRowNode AnyClaim duplicateOnly

rowTwo : Node
rowTwo = MkNode 2 OutcomeRowNode AnyClaim bottom

thresholdFinding : Node
thresholdFinding = MkNode 3 FindingNode ThresholdClaim bottom

anyFinding : Node
anyFinding = MkNode 4 FindingNode AnyClaim bottom

graph : Graph
graph = MkGraph
  [rowOne, rowTwo, thresholdFinding, anyFinding]
  [ MkEdge 3 1 RecipeScope, MkEdge 3 2 RowScope
  , MkEdge 4 1 RowScope, MkEdge 4 2 RowScope ]

propagated : Graph
-- Three rounds reach the fixed point here (the general Kleene
-- bound is `heightBound graph` = 29; the soundness check below
-- verifies this instance is a fixed point satisfying every edge).
propagated = propagate 3 graph

-- The threshold finding inherits the duplicate ground at recipe
-- scope (the edge widens row scope to recipe scope).
thresholdState : lookupState 3 (nodes propagated)
               = MkElement (MkGrounds False False True False) RecipeScope
thresholdState = Refl

-- The fixed point satisfies every edge constraint.
sound : soundBool propagated = True
sound = Refl

-- Threshold falls; any survives through row two.
thresholdFalls : survivesBool propagated thresholdFinding = False
thresholdFalls = Refl

anySurvives : survivesBool propagated anyFinding = True
anySurvives = Refl

-- Propagating the fixed point changes nothing (idempotence, this
-- instance; the general statement is a stated obligation).
idempotentHere : lookupState 3 (nodes (propagate 1 propagated))
               = lookupState 3 (nodes propagated)
idempotentHere = Refl
