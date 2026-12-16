-- SPDX-License-Identifier: MPL-2.0
-- Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
--
-- POSITIVE CONTROL (E0-32).  The counterpart of
-- tests/reject/WithdrawnOutcomeSurvives.idr: a token that rests on an
-- outcome row other than the withdrawn one survives its withdrawal; the
-- token that rested on the withdrawn row does not.
-- test/retraction_test.exs runs the same case through the runtime mirror
-- (Hypatia.Verdict.Retraction).

module OtherOutcomeTokenSurvives

import Data.List.Elem
import Hypatia.ABI.Retraction

%default total
%unbound_implicits off

rowOne : Assumption
rowOne = OutcomeA "row-1"

rowTwo : Assumption
rowTwo = OutcomeA "row-2"

ctx : List Assumption
ctx = [rowOne, rowTwo]

-- Withdrawing row 1 retracts the first assumption.
withdrawOne : Retraction OtherOutcomeTokenSurvives.ctx [rowTwo]
withdrawOne = First

tokenOne : Dependent OtherOutcomeTokenSurvives.ctx
tokenOne = RestsOn [rowOne] (Keep (Drop Done))

tokenTwo : Dependent OtherOutcomeTokenSurvives.ctx
tokenTwo = RestsOn [rowTwo] (Drop (Keep Done))

-- The finding survives, through token two.
findingSurvives : AnySurvives [rowTwo] [tokenOne, tokenTwo]
findingSurvives = ThereS (HereS (Keep Done))

-- What it survives by is token two's support, now under the retracted context.
survivesByTwo : support (survivor OtherOutcomeTokenSurvives.withdrawOne OtherOutcomeTokenSurvives.findingSurvives) = [rowTwo]
survivesByTwo = Refl

-- Token one does not survive: row 1 is gone from [rowTwo].
tokenOneDies : Not (Thin [rowOne] [rowTwo])
tokenOneDies = retractedSupportDies Here (\e => case e of
  Here impossible
  There e' impossible)
