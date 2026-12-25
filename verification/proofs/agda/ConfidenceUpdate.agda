{-# OPTIONS --safe --without-K --cubical-compatible --double-check #-}
-- SPDX-License-Identifier: MPL-2.0
-- Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
--
-- Model of the learned confidence update: lib/outcome_tracker.ex,
-- update_confidence_file/5 (lines 1733-1767) and bayesian_update/3
-- (lines 1903-1919), composed with DispatchCaps.  Builtins only.
--
-- Difference from the code.  The code works in IEEE doubles.  Here the prior
-- is a natural number of thousandths and the result is an exact fraction
-- n / d of natural numbers, compared by cross-multiplication.  With prior
-- p/1000, s successes and f adverse outcomes the code's posterior is
--   (10 * p/1000 + s) / (10 + s + f)  =  (p + 100 s) / (1000 + 100 s + 100 f),
-- using alpha_prior + beta_prior = 10 (lines 1906-1907), which is exact over
-- the rationals and only approximate in doubles.  Rounding to 4 places
-- (line 1766) is not modelled.
--
-- NOT modelled: ConfidenceAnnealing.anneal/2 (line 1760), which uses log and
-- exp.  The value stored as "confidence" is the annealed one; the range
-- theorem here is about the value before annealing ("confidence_raw").  The
-- dispatch theorems at the end hold for any function from the learned value
-- to a confidence, so they cover annealing and rounding.
--
-- Which rows count as a success or an adverse outcome is the E0 gate
-- (E0Model.agda); here an outcome is already classified.
module ConfidenceUpdate where

open import Agda.Builtin.Bool
open import Agda.Builtin.Nat
open import Agda.Builtin.List
open import Agda.Builtin.Equality
open import DispatchCaps

-- A classified outcome.  `adverse` is a qualified failure or false positive:
-- the code adds the two counts (line 1750).
data Outcome : Set where
  success adverse ignored : Outcome

data Frac : Set where
  _/_ : Nat → Nat → Frac

record _×_ (A B : Set) : Set where
  constructor _,_
  field
    fst : A
    snd : B

-- 1/10 ≤ n/d ≤ 99/100, by cross-multiplication (floor line 22, cap line 21).
InRange : Frac → Set
InRange (n / d) = ((10 * n < d) ≡ false) × ((99 * d < 100 * n) ≡ false)

-- max floor, then min cap; lines 1916-1918.
clampSel : Bool → Bool → Nat → Nat → Frac
clampSel true  _     _ _ = 1 / 10
clampSel false true  _ _ = 99 / 100
clampSel false false n d = n / d

clamp : Nat → Nat → Frac
clamp n d = clampSel (10 * n < d) (99 * d < 100 * n) n d

-- bayesian_update/3; lines 1903-1919.
bayes : Nat → Nat → Nat → Frac
bayes p s f = clamp (p + 100 * s) (1000 + 100 * s + 100 * f)

-- raw_confidence; lines 1746-1751.  With no qualified outcome the prior is
-- returned as it is, with no clamp.
upd : Nat → Nat → Nat → Frac
upd p s f with s + f
... | zero  = p / 1000
... | suc _ = bayes p s f

-- The counts; qualified_outcome_counts/1 after classification.
cs : List Outcome → Nat
cs [] = 0
cs (success ∷ xs) = suc (cs xs)
cs (_ ∷ xs) = cs xs

cf : List Outcome → Nat
cf [] = 0
cf (adverse ∷ xs) = suc (cf xs)
cf (_ ∷ xs) = cf xs

-- The learned value (before annealing) of a prior and an outcome log.  The
-- code recomputes it from the whole log and the saved prior
-- ("confidence_prior", lines 1744 and 1765); it is not an incremental update.
learned : Nat → List Outcome → Frac
learned p xs = upd p (cs xs) (cf xs)

-- 1. Range.  The clamp is in range for every numerator and denominator, so
-- for every prior, in range or not.
clampInRange : ∀ n d → InRange (clamp n d)
clampInRange n d with 10 * n < d in e1 | 99 * d < 100 * n in e2
... | true  | _     = refl , refl
... | false | true  = refl , refl
... | false | false = e1 , e2

-- With at least one qualified outcome the learned value is in [0.10, 0.99].
updInRange : ∀ p s f → (0 < s + f) ≡ true → InRange (upd p s f)
updInRange p s f h with s + f
updInRange p s f () | zero
... | suc _ = clampInRange (p + 100 * s) (1000 + 100 * s + 100 * f)

-- Refuted without that hypothesis: with no qualified outcome an in-range
-- prior of 1.0 stays 1.0, above the cap; and 0.05 stays below the floor.
noOutcomeAboveCap : learned 1000 [] ≡ 1000 / 1000
noOutcomeAboveCap = refl

aboveCap : (99 * 1000 < 100 * 1000) ≡ true
aboveCap = refl

noOutcomeBelowFloor : learned 50 (ignored ∷ []) ≡ 50 / 1000
noOutcomeBelowFloor = refl

belowFloor : (10 * 50 < 1000) ≡ true
belowFloor = refl

-- 2. Order.  The learned value is the same for every permutation of the log.
data Perm : List Outcome → List Outcome → Set where
  same  : ∀ {xs} → Perm xs xs
  skip  : ∀ x {xs ys} → Perm xs ys → Perm (x ∷ xs) (x ∷ ys)
  swap  : ∀ x y xs → Perm (x ∷ y ∷ xs) (y ∷ x ∷ xs)
  trans : ∀ {xs ys zs} → Perm xs ys → Perm ys zs → Perm xs zs

cong : ∀ {A B : Set} (g : A → B) {a b} → a ≡ b → g a ≡ g b
cong g refl = refl

tr : ∀ {A : Set} {a b c : A} → a ≡ b → b ≡ c → a ≡ c
tr refl e = e

csSkip : ∀ x {a b} → cs a ≡ cs b → cs (x ∷ a) ≡ cs (x ∷ b)
csSkip success e = cong suc e
csSkip adverse e = e
csSkip ignored e = e

cfSkip : ∀ x {a b} → cf a ≡ cf b → cf (x ∷ a) ≡ cf (x ∷ b)
cfSkip success e = e
cfSkip adverse e = cong suc e
cfSkip ignored e = e

csSwap : ∀ x y xs → cs (x ∷ y ∷ xs) ≡ cs (y ∷ x ∷ xs)
csSwap success success _ = refl
csSwap success adverse _ = refl
csSwap success ignored _ = refl
csSwap adverse success _ = refl
csSwap adverse adverse _ = refl
csSwap adverse ignored _ = refl
csSwap ignored success _ = refl
csSwap ignored adverse _ = refl
csSwap ignored ignored _ = refl

cfSwap : ∀ x y xs → cf (x ∷ y ∷ xs) ≡ cf (y ∷ x ∷ xs)
cfSwap success success _ = refl
cfSwap success adverse _ = refl
cfSwap success ignored _ = refl
cfSwap adverse success _ = refl
cfSwap adverse adverse _ = refl
cfSwap adverse ignored _ = refl
cfSwap ignored success _ = refl
cfSwap ignored adverse _ = refl
cfSwap ignored ignored _ = refl

csPerm : ∀ {xs ys} → Perm xs ys → cs xs ≡ cs ys
csPerm same = refl
csPerm (skip x p) = csSkip x (csPerm p)
csPerm (swap x y xs) = csSwap x y xs
csPerm (trans p q) = tr (csPerm p) (csPerm q)

cfPerm : ∀ {xs ys} → Perm xs ys → cf xs ≡ cf ys
cfPerm same = refl
cfPerm (skip x p) = cfSkip x (cfPerm p)
cfPerm (swap x y xs) = cfSwap x y xs
cfPerm (trans p q) = tr (cfPerm p) (cfPerm q)

updCong : ∀ p {s s' f f'} → s ≡ s' → f ≡ f' → upd p s f ≡ upd p s' f'
updCong p refl refl = refl

orderIndependent : ∀ p {xs ys} → Perm xs ys → learned p xs ≡ learned p ys
orderIndependent p q = updCong p (csPerm q) (cfPerm q)

-- 3. Composition with dispatch.  `toC` is any way of turning the learned
-- value into the confidence that the router reads (annealing, rounding).
-- No log of outcomes lifts an ownership cap or the cap on a non-exact match.
-- These two are instances of the DispatchCaps theorems, which hold for every
-- confidence: they follow because the caps ignore confidence.  They use no
-- property of the update and are not facts about learning.
learningCannotLiftOwnershipCap :
  ∀ (toC : Frac → Nat) {cap} → Capped cap → ∀ p xs k →
  recipeStrategy cap (toC (learned p xs)) k ≡ reportOnly
learningCannotLiftOwnershipCap toC c p xs k = ownershipCapHolds c (toC (learned p xs)) k

learningCannotAutoNonExact :
  ∀ (toC : Frac → Nat) cap p xs →
  recipeStrategy cap (toC (learned p xs)) other ≡ autoExecute → ⊥
learningCannotAutoNonExact toC cap p xs = nonExactNeverAuto cap (toC (learned p xs))
