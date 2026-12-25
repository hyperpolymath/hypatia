{-# OPTIONS --safe --without-K --cubical-compatible --double-check #-}
-- SPDX-License-Identifier: MPL-2.0
-- Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
--
-- One arithmetic lemma.  This file models NO source function: annealing
-- itself is not modelled, so the range of the stored confidence is NOT
-- proved.  The lemma is about the one step of annealing that can be stated
-- exactly:
-- lib/confidence_annealing.ex, anneal_with_temperature/2 (lines 333-346).
-- Builtins only.
--
-- The form of the source.  Annealing is NOT a mix  (1 - t) * raw + t * target.
-- It is: clamp raw to [0.001, 0.999] (line 335), take the logit (line 338),
-- divide the logit by 1 + T (line 342), take the sigmoid (line 345).
--
-- log and exp are NOT modelled.  What is proved is about line 342 only: for a
-- temperature T = a / b >= 0, dividing by 1 + T never grows the size of the
-- logit.  The logit keeps its sign (its size is multiplied by b / (a + b),
-- which is not negative) and T = 0 leaves it as it is.
--
-- What follows on paper and is NOT checked here: since the sigmoid is
-- increasing and is the inverse of the logit, and logit 0.5 = 0, the annealed
-- value lies between 0.5 and the clamped raw value; so a raw value in
-- [0.10, 0.99] (ConfidenceUpdate.agda, updInRange) gives a stored value in
-- [0.10, 0.99].  That step needs facts about real log and exp, and says
-- nothing about the doubles of :math.log and :math.exp.
--
-- T >= 0 is a hypothesis of the model (a and b are natural numbers).  The
-- source names a least temperature of 0.01 (line 72) and a reheat cap of 1.0
-- (line 78), and compute_temperature/1 takes max with 0.01 (line 309); that
-- the temperature read from a saved state is never negative is not
-- proved here.
module AnnealingBound where

open import Agda.Builtin.Nat
open import Agda.Builtin.Equality

infix 4 _≤_

data _≤_ : Nat → Nat → Set where
  z≤n : ∀ {n} → zero ≤ n
  s≤s : ∀ {m n} → m ≤ n → suc m ≤ suc n

≤-refl : ∀ n → n ≤ n
≤-refl zero = z≤n
≤-refl (suc n) = s≤s (≤-refl n)

≤-step : ∀ {m n} → m ≤ n → m ≤ suc n
≤-step z≤n = z≤n
≤-step (s≤s p) = s≤s (≤-step p)

≤-+ˡ : ∀ q {r s} → r ≤ s → r ≤ q + s
≤-+ˡ zero p = p
≤-+ˡ (suc q) p = ≤-step (≤-+ˡ q p)

+-mono : ∀ {p q r s} → p ≤ q → r ≤ s → (p + r) ≤ (q + s)
+-mono {q = q} z≤n h = ≤-+ˡ q h
+-mono (s≤s g) h = s≤s (+-mono g h)

-- The logit has size m (any unit).  The scaled logit has size
-- m * b / (a + b), where T = a / b.  Cross-multiplied: m * b <= m * (a + b).
scaledNotLarger : ∀ m a b → (m * b) ≤ (m * (a + b))
scaledNotLarger zero a b = z≤n
scaledNotLarger (suc m) a b = +-mono (≤-+ˡ a (≤-refl b)) (scaledNotLarger m a b)

-- T = 0 (a = 0) leaves the logit as it is.
zeroTemperatureIsIdentity : ∀ m b → m * (0 + b) ≡ m * b
zeroTemperatureIsIdentity m b = refl

-- An easy value: T = 1 halves the logit (size 6 becomes 3: 6 * 1 = 3 * 2).
halves : 6 * 1 ≡ 3 * (1 + 1)
halves = refl
