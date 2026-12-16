-- SPDX-License-Identifier: MPL-2.0
-- Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
--
-- POSITIVE CONTROL (E0-07).  The counterpart of
-- tests/reject/FibreDroppingCorrection.idr: relabelling a node's
-- kind preserves every fibre (echo witness set), and the echo over
-- a support names the specific witness resting on it.
-- test/typing_correction_test.exs runs the same cases through the
-- runtime mirror.

module FibrePreservingRelabel

import Hypatia.ABI.DecisionEvidenceGraph

%default total
%unbound_implicits off

finding : Node
finding = MkNode 0 FindingNode AnyClaim bottom

decision : Node
decision = MkNode 0 DecisionNode AnyClaim bottom

row1 : Node
row1 = MkNode 1 OutcomeRowNode AnyClaim bottom

row2 : Node
row2 = MkNode 2 OutcomeRowNode AnyClaim bottom

before : Graph
before = MkGraph [finding, row1, row2]
                 [MkEdge 0 1 RowScope, MkEdge 0 2 RowScope]

after : Graph
after = MkGraph [decision, row1, row2]
                [MkEdge 0 1 RowScope, MkEdge 0 2 RowScope]

-- Relabel preserves fibres.
relabelPreserves : So (fibrePreserved before after)
relabelPreserves = Oh

-- The echo over row 1 has the finding's edge as its witness.
echoWitness : Echo (restsOn before) 1
echoWitness = (MkEdge 0 1 RowScope ** Refl)
