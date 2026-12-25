{-# OPTIONS --safe --without-K --cubical-compatible --double-check #-}
-- SPDX-License-Identifier: MPL-2.0
-- Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
--
-- Model of the dispatch tier of a recipe: lib/triangle_router.ex,
-- recipe_strategy/2 (lines 137-142) and the functions it calls.  Builtins only.
--
-- What is proved: the symbolic caps (ownership policy, kind of match) hold for
-- every confidence value, so no learned confidence can lift them; and
-- auto-execute needs the threshold.  What is refuted: that auto-execute needs
-- a confidence inside [0, 1].
--
-- Difference from the code.  The code compares IEEE doubles (or integers)
-- with 0.95 and 0.85.  Here a confidence is a natural number of thousandths,
-- so 950 stands for 0.95 and 850 for 0.85.  A double strictly between two
-- thousandths has no counterpart, and neither has a negative one; nothing
-- here speaks about rounding in how a confidence is computed.  The theorems
-- about caps do not look at the number at all, so they do not depend on this.
-- A value that is not a number takes dispatch_strategy/1's second clause
-- (report only, line 84) and is outside the model.  Reading the ownership
-- policy file into a cap (lines 108-131) is outside the model too.
module DispatchCaps where

open import Agda.Builtin.Bool
open import Agda.Builtin.Nat
open import Agda.Builtin.Equality

data ⊥ : Set where

-- The three tiers; lines 72-74.
data Tier : Set where
  reportOnly review autoExecute : Tier

-- Kind of match; lines 95-98.  `other` is every kind that is not "exact",
-- no kind (nil) included: the code has one clause for all of them (line 96).
data Kind : Set where
  exact other : Kind

-- ownership_cap/1; lines 129-130.  `noCap` is nil.
data Cap : Set where
  noCap squabblerOwned reportToOwner flagOnly : Cap

-- dispatch_strategy/1; lines 76-82, thresholds from lines 24-25.
-- `c < 950 ≡ false` is the code's `confidence >= 0.95`.
dispatchStrategy : Nat → Tier
dispatchStrategy c with c < 950 | c < 850
... | false | _     = autoExecute
... | true  | false = review
... | true  | true  = reportOnly

-- cap_strategy/2; lines 95-97.
capStrategy : Tier → Kind → Tier
capStrategy autoExecute exact = autoExecute
capStrategy autoExecute other = review
capStrategy t           _     = t

-- strategy_for/2; lines 101-102.
strategyFor : Nat → Kind → Tier
strategyFor c k = capStrategy (dispatchStrategy c) k

-- recipe_strategy/2; lines 137-142.
recipeStrategy : Cap → Nat → Kind → Tier
recipeStrategy noCap c k = strategyFor c k
recipeStrategy _     _ _ = reportOnly

-- 1. An ownership cap gives report-only for every confidence and kind.
data Capped : Cap → Set where
  sq : Capped squabblerOwned
  ro : Capped reportToOwner
  fo : Capped flagOnly

ownershipCapHolds : ∀ {cap} → Capped cap → ∀ c k → recipeStrategy cap c k ≡ reportOnly
ownershipCapHolds sq _ _ = refl
ownershipCapHolds ro _ _ = refl
ownershipCapHolds fo _ _ = refl

-- 2. A match that is not exact never auto-executes, for every confidence.
capNotAuto : ∀ t → capStrategy t other ≡ autoExecute → ⊥
capNotAuto reportOnly ()
capNotAuto review ()
capNotAuto autoExecute ()

nonExactNeverAuto : ∀ cap c → recipeStrategy cap c other ≡ autoExecute → ⊥
nonExactNeverAuto noCap c e = capNotAuto (dispatchStrategy c) e
nonExactNeverAuto squabblerOwned _ ()
nonExactNeverAuto reportToOwner _ ()
nonExactNeverAuto flagOnly _ ()

-- 3. Auto-execute needs: no ownership cap, an exact match, and the threshold.
capAuto : ∀ t k → capStrategy t k ≡ autoExecute → t ≡ autoExecute
capAuto autoExecute _ _ = refl
capAuto reportOnly exact ()
capAuto reportOnly other ()
capAuto review exact ()
capAuto review other ()

dispatchAuto : ∀ c → dispatchStrategy c ≡ autoExecute → (c < 950) ≡ false
dispatchAuto c e with c < 950 | c < 850
... | false | _     = refl
dispatchAuto c () | true | false
dispatchAuto c () | true | true

autoNeedsNoCap : ∀ cap c k → recipeStrategy cap c k ≡ autoExecute → cap ≡ noCap
autoNeedsNoCap noCap _ _ _ = refl
autoNeedsNoCap squabblerOwned _ _ ()
autoNeedsNoCap reportToOwner _ _ ()
autoNeedsNoCap flagOnly _ _ ()

autoNeedsExact : ∀ cap c k → recipeStrategy cap c k ≡ autoExecute → k ≡ exact
autoNeedsExact _ _ exact _ = refl
autoNeedsExact cap c other e with nonExactNeverAuto cap c e
... | ()

autoNeedsThreshold : ∀ cap c k → recipeStrategy cap c k ≡ autoExecute → (c < 950) ≡ false
autoNeedsThreshold noCap c k e = dispatchAuto c (capAuto (dispatchStrategy c) k e)
autoNeedsThreshold squabblerOwned _ _ ()
autoNeedsThreshold reportToOwner _ _ ()
autoNeedsThreshold flagOnly _ _ ()

-- 4. The kind cap only lowers a tier.
rank : Tier → Nat
rank reportOnly  = 0
rank review      = 1
rank autoExecute = 2

capOnlyLowers : ∀ t k → (rank t < rank (capStrategy t k)) ≡ false
capOnlyLowers reportOnly  exact = refl
capOnlyLowers reportOnly  other = refl
capOnlyLowers review      exact = refl
capOnlyLowers review      other = refl
capOnlyLowers autoExecute exact = refl
capOnlyLowers autoExecute other = refl

-- 5. Refuted: "auto-execute only on a confidence in [0, 1]".  The code checks
-- no upper bound (line 76 asks only is_number), so 1.001 auto-executes.
-- With a qualified outcome the update clamps to 0.99 (lib/outcome_tracker.ex,
-- @confidence_cap, line 21; see ConfidenceUpdate.agda), so such a value comes
-- only from a prior in a recipe file
-- that no outcome has yet updated; the router itself does not refuse it.
outOfRangeAutoExecutes : recipeStrategy noCap 1001 exact ≡ autoExecute
outOfRangeAutoExecutes = refl

-- Edges of the thresholds.
edge949 : recipeStrategy noCap 949 exact ≡ review
edge949 = refl
edge950 : recipeStrategy noCap 950 exact ≡ autoExecute
edge950 = refl
edge849 : recipeStrategy noCap 849 exact ≡ reportOnly
edge849 = refl
