{-# OPTIONS --safe --without-K --cubical-compatible #-}
-- SPDX-License-Identifier: MPL-2.0
-- Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
--
-- QLemmas.agda: facts about absolute value and distance on the
-- rationals that agda-stdlib v2.3 does not state, used by Reals.agda.

module QLemmas where

open import Data.Nat as ℕ using (zero; suc)
open import Data.Integer as ℤ using (+_; -[1+_]; +[1+_])
open import Data.Rational
open import Data.Rational.Properties
open import Data.Sum using (inj₁; inj₂)
open import Relation.Binary.PropositionalEquality
import Data.Rational.Solver as ℚS

------------------------------------------------------------------------
-- Absolute value bounds

p≤∣p∣ : ∀ p → p ≤ ∣ p ∣
p≤∣p∣ (mkℚ (+ n) d c)        = ≤-refl
p≤∣p∣ p@(mkℚ -[1+ n ] d c)   = <⇒≤ (neg<pos p ∣ p ∣)

-p≤∣p∣ : ∀ p → - p ≤ ∣ p ∣
-p≤∣p∣ (mkℚ (+ zero) d c)     = ≤-refl
-p≤∣p∣ p@(mkℚ +[1+ n ] d c)   = <⇒≤ (neg<pos (- p) ∣ p ∣)
-p≤∣p∣ (mkℚ -[1+ n ] d c)     = ≤-refl

-- If p and -p are both at most q, so is ∣ p ∣.
∣p∣≤ : ∀ {p q} → p ≤ q → - p ≤ q → ∣ p ∣ ≤ q
∣p∣≤ {p} {q} p≤q -p≤q with ∣p∣≡p∨∣p∣≡-p p
... | inj₁ e = subst (_≤ q) (sym e) p≤q
... | inj₂ e = subst (_≤ q) (sym e) -p≤q

------------------------------------------------------------------------
-- Ring identities used below

private
  open ℚS.+-*-Solver

  neg-diff : ∀ a b → - (a - b) ≡ b - a
  neg-diff = solve 2 (λ a b → :- (a :- b) := b :- a) refl

  diff-split : ∀ a b c → (a - b) + (b - c) ≡ a - c
  diff-split = solve 3 (λ a b c → (a :- b) :+ (b :- c) := a :- c) refl

  sub-add : ∀ a b → (a - b) + b ≡ a
  sub-add = solve 2 (λ a b → (a :- b) :+ b := a) refl

  add-sub : ∀ a b → (a + b) - b ≡ a
  add-sub = solve 2 (λ a b → (a :+ b) :- b := a) refl

  diff-sum : ∀ a b c d → (a + b) - (c + d) ≡ (a - c) + (b - d)
  diff-sum = solve 4 (λ a b c d → (a :+ b) :- (c :+ d) := (a :- c) :+ (b :- d)) refl

  diff-neg : ∀ a b → (- a) - (- b) ≡ - (a - b)
  diff-neg = solve 2 (λ a b → (:- a) :- (:- b) := :- (a :- b)) refl

  diff-scale : ∀ q a b → q * a - q * b ≡ q * (a - b)
  diff-scale = solve 3 (λ q a b → q :* a :- q :* b := q :* (a :- b)) refl

------------------------------------------------------------------------
-- Moving a summand across ≤

≤-sub : ∀ {p q r} → p ≤ q + r → p - r ≤ q
≤-sub {p} {q} {r} p≤q+r = ≤-trans (+-monoˡ-≤ (- r) p≤q+r) (≤-reflexive (add-sub q r))

≤-unsub : ∀ {p q r} → p - r ≤ q → p ≤ q + r
≤-unsub {p} {q} {r} p-r≤q = ≤-trans (≤-reflexive (sym (sub-add p r))) (+-monoˡ-≤ r p-r≤q)

≤-addʳ : ∀ {p r} → 0ℚ ≤ r → p ≤ p + r
≤-addʳ {p} {r} 0≤r = ≤-trans (≤-reflexive (sym (+-identityʳ p))) (+-monoʳ-≤ p 0≤r)

------------------------------------------------------------------------
-- Distance

dist-self : ∀ a → ∣ a - a ∣ ≡ 0ℚ
dist-self a = cong ∣_∣ (+-inverseʳ a)

dist-sym : ∀ a b → ∣ a - b ∣ ≡ ∣ b - a ∣
dist-sym a b = trans (sym (∣-p∣≡∣p∣ (a - b))) (cong ∣_∣ (neg-diff a b))

dist-tri : ∀ a b c → ∣ a - c ∣ ≤ ∣ a - b ∣ + ∣ b - c ∣
dist-tri a b c = subst (λ z → ∣ z ∣ ≤ ∣ a - b ∣ + ∣ b - c ∣) (diff-split a b c)
                       (∣p+q∣≤∣p∣+∣q∣ (a - b) (b - c))

-- From a distance bound, each side is within ε of the other.
dist⇒≤ : ∀ {a b ε} → ∣ a - b ∣ ≤ ε → a ≤ b + ε
dist⇒≤ {a} {b} {ε} d = ≤-trans (≤-unsub {a} {ε} {b} (≤-trans (p≤∣p∣ (a - b)) d)) (≤-reflexive (+-comm ε b))

dist⇒≥ : ∀ {a b ε} → ∣ a - b ∣ ≤ ε → b ≤ a + ε
dist⇒≥ {a} {b} {ε} d = dist⇒≤ {b} {a} {ε} (subst (_≤ ε) (dist-sym a b) d)

-- Two one-sided bounds give a distance bound.
≤⇒dist : ∀ {a b ε} → a ≤ b + ε → b ≤ a + ε → ∣ a - b ∣ ≤ ε
≤⇒dist {a} {b} {ε} a≤ b≤ = ∣p∣≤
  (≤-sub (subst (a ≤_) (+-comm b ε) a≤))
  (subst (_≤ ε) (sym (neg-diff a b)) (≤-sub (subst (b ≤_) (+-comm a ε) b≤)))

-- The distance of absolute values is at most the distance.
dist-∣∣ : ∀ a b → ∣ ∣ a ∣ - ∣ b ∣ ∣ ≤ ∣ a - b ∣
dist-∣∣ a b = ≤⇒dist
  (≤-trans (subst (λ z → ∣ z ∣ ≤ ∣ a - b ∣ + ∣ b ∣) (sub-add a b) (∣p+q∣≤∣p∣+∣q∣ (a - b) b))
           (≤-reflexive (+-comm ∣ a - b ∣ ∣ b ∣)))
  (≤-trans (subst (λ z → ∣ z ∣ ≤ ∣ b - a ∣ + ∣ a ∣) (sub-add b a) (∣p+q∣≤∣p∣+∣q∣ (b - a) a))
           (≤-reflexive (trans (cong (_+ ∣ a ∣) (dist-sym b a)) (+-comm ∣ a - b ∣ ∣ a ∣))))

-- Distance of sums, negations and scalings.
dist-+ : ∀ a b c d → ∣ (a + b) - (c + d) ∣ ≤ ∣ a - c ∣ + ∣ b - d ∣
dist-+ a b c d = subst (λ z → ∣ z ∣ ≤ ∣ a - c ∣ + ∣ b - d ∣) (sym (diff-sum a b c d))
                       (∣p+q∣≤∣p∣+∣q∣ (a - c) (b - d))

dist-neg : ∀ a b → ∣ (- a) - (- b) ∣ ≡ ∣ a - b ∣
dist-neg a b = trans (cong ∣_∣ (diff-neg a b)) (∣-p∣≡∣p∣ (a - b))

dist-scale : ∀ q a b → ∣ q * a - q * b ∣ ≡ ∣ q ∣ * ∣ a - b ∣
dist-scale q a b = trans (cong ∣_∣ (diff-scale q a b)) (∣p*q∣≡∣p∣*∣q∣ q (a - b))

-- max is 1-Lipschitz in each argument together.
dist-⊔ : ∀ {a b c d ε} → ∣ a - c ∣ ≤ ε → ∣ b - d ∣ ≤ ε → ∣ (a ⊔ b) - (c ⊔ d) ∣ ≤ ε
dist-⊔ {a} {b} {c} {d} {ε} ac bd = ≤⇒dist {a ⊔ b} {c ⊔ d} {ε}
  (⊔-lub (≤-trans (dist⇒≤ {a} {c} ac) (+-monoˡ-≤ ε (p≤p⊔q c d)))
         (≤-trans (dist⇒≤ {b} {d} bd) (+-monoˡ-≤ ε (p≤q⊔p c d))))
  (⊔-lub (≤-trans (dist⇒≥ {a} {c} ac) (+-monoˡ-≤ ε (p≤p⊔q a b)))
         (≤-trans (dist⇒≥ {b} {d} bd) (+-monoˡ-≤ ε (p≤q⊔p a b))))

-- Four-step triangle inequality.
dist-tri4 : ∀ a b c d e → ∣ a - e ∣ ≤ ∣ a - b ∣ + (∣ b - c ∣ + (∣ c - d ∣ + ∣ d - e ∣))
dist-tri4 a b c d e = ≤-trans (dist-tri a b e)
  (+-monoʳ-≤ ∣ a - b ∣ (≤-trans (dist-tri b c e) (+-monoʳ-≤ ∣ b - c ∣ (dist-tri c d e))))

-- Chaining "within ε" bounds.
≤+-trans : ∀ {a b c ε δ} → a ≤ b + ε → b ≤ c + δ → a ≤ c + (δ + ε)
≤+-trans {a} {b} {c} {ε} {δ} p q =
  ≤-trans p (≤-trans (+-monoˡ-≤ ε q) (≤-reflexive (+-assoc c δ ε)))
