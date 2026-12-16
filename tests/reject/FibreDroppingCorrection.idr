-- SPDX-License-Identifier: MPL-2.0
-- Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
--
-- EXPECTED REJECTION (E0-07).  scripts/check-verdicts.sh passes only if
-- Idris2 refuses this module, and only at the declaration `invalid`.
-- Every other declaration must typecheck, so that the refusal is for
-- the stated reason and not for a missing import or a typo.
--
-- Must fail: a correction that drops the finding's support on row 2
-- does not preserve fibres.  Witness loss is only legitimate when
-- explicit and recorded; claiming preservation while dropping a
-- witness must not typecheck.
--
-- EXPECT: Mismatch between: True and False.

module FibreDroppingCorrection

import Hypatia.ABI.DecisionEvidenceGraph

%default total
%unbound_implicits off

finding : Node
finding = MkNode 0 FindingNode AnyClaim bottom

row1 : Node
row1 = MkNode 1 OutcomeRowNode AnyClaim bottom

row2 : Node
row2 = MkNode 2 OutcomeRowNode AnyClaim bottom

before : Graph
before = MkGraph [finding, row1, row2]
                 [MkEdge 0 1 RowScope, MkEdge 0 2 RowScope]

after : Graph
after = MkGraph [finding, row1, row2] [MkEdge 0 1 RowScope]

-- The drop really happened: row 2's fibre is now empty.
row2FibreEmptied : fibreWitnesses after 2 = []
row2FibreEmptied = Refl

-- ...so preservation cannot be claimed.  This must not typecheck.
invalid : So (fibrePreserved before after)
invalid = Oh
