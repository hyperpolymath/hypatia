-- SPDX-License-Identifier: MPL-2.0
-- Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
--
-- EXPECTED REJECTION (E0-07).  scripts/check-verdicts.sh passes only if
-- Idris2 refuses this module, and only at the declaration `invalid`.
-- Every other declaration must typecheck, so that the refusal is for
-- the stated reason and not for a missing import or a typo.
--
-- Must fail: once duplicate and superseded grounds have joined, the
-- element is not below the duplicate-only element.  There is no
-- un-join; a weaker second withdrawal cannot weaken the first.
--
-- EXPECT: Mismatch between: True and False.

module WeakeningWithdrawal

import Hypatia.ABI.DecisionEvidenceGraph

%default total
%unbound_implicits off

duplicateOnly : Element
duplicateOnly = MkElement (MkGrounds False False True False) RowScope

supersededOnly : Element
supersededOnly = MkElement (MkGrounds False False False True) RowScope

joined : Element
joined = joinElement duplicateOnly supersededOnly

-- The joined element is above each input (joinUpperBound)...
joinedAboveDuplicate : So (leqBool duplicateOnly joined)
joinedAboveDuplicate = joinUpperBound duplicateOnly supersededOnly

-- ...and not below the weaker one.  This must not typecheck.
invalid : So (leqBool joined duplicateOnly)
invalid = Oh
