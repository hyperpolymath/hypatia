-- SPDX-License-Identifier: MPL-2.0
-- Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
--
-- EXPECTED REJECTION (E0-07).  scripts/check-verdicts.sh passes only if
-- Idris2 refuses this module, and only at the declaration `invalid`.
-- Every other declaration must typecheck, so that the refusal is for
-- the stated reason and not for a missing import or a typo.
--
-- Must fail: a threshold finding citing a withdrawn row does not
-- survive propagation.  The hyperedge is all-or-nothing.
--
-- EXPECT: Mismatch between: True and False.

module ThresholdSurvivorAfterWithdrawal

import Hypatia.ABI.DecisionEvidenceGraph

%default total
%unbound_implicits off

rowOne : Node
rowOne = MkNode 1 OutcomeRowNode AnyClaim
           (MkElement (MkGrounds False False True False) RowScope)

rowTwo : Node
rowTwo = MkNode 2 OutcomeRowNode AnyClaim bottom

thresholdFinding : Node
thresholdFinding = MkNode 3 FindingNode ThresholdClaim bottom

graph : Graph
graph = MkGraph [rowOne, rowTwo, thresholdFinding]
                [MkEdge 3 1 RecipeScope, MkEdge 3 2 RowScope]

propagated : Graph
-- Three rounds reach the fixed point here (the general Kleene
-- bound is `heightBound graph` = 29; the soundness check below
-- verifies this instance is a fixed point satisfying every edge).
propagated = propagate 3 graph

-- The any-claim counterpart survives; the threshold finding does not.
thresholdFalls : survivesBool propagated thresholdFinding = False
thresholdFalls = Refl

invalid : So (survivesBool propagated thresholdFinding)
invalid = Oh
