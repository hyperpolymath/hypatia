-- SPDX-License-Identifier: MPL-2.0
-- Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
--
-- EXPECTED REJECTION (E0-32).  scripts/check-verdicts.sh passes only if
-- Idris2 refuses this module, and only at the declaration `invalid`.  Every
-- other declaration must typecheck, so that the refusal is for the stated
-- reason and not for a missing import or a typo.
--
-- Must fail: withdrawing the outcome row retracts the only assumption the
-- token rests on, so its support [row] does not thin into the empty
-- context and the token cannot survive.
--
-- EXPECT: Mismatch between: [?x] and [].

module WithdrawnOutcomeSurvives

import Hypatia.ABI.Retraction

%default total
%unbound_implicits off

row : Assumption
row = OutcomeA "row-1"

-- The token rests on the outcome row it cites.
token : Dependent [row]
token = RestsOn [row] (Keep Done)

invalid : Dependent []
invalid = survivesDependent (First {x = row} {g = []}) token (Keep Done)
