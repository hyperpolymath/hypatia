{-# OPTIONS --safe --without-K --cubical-compatible #-}
-- SPDX-License-Identifier: MPL-2.0
-- Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
--
-- Reals.agda: milestone M0 of docs/proofs/HANDOVER-neural-convergence.adoc.
--
-- Constructive reals as Bishop regular sequences of rationals:
--
--   x : ℕ → ℚ   with   ∣ x m - x n ∣ ≤ u m + u n,   u n = 1/(n+1).
--
-- Equality is the setoid  x ≈ y  iff  ∀ n → ∣ x n - y n ∣ ≤ 2·u n,
-- never propositional equality. Every operation carries its modulus
-- explicitly; nothing here postulates, assumes excluded middle or
-- uses a TERMINATING pragma.

module Reals where

open import Data.Nat as ℕ using (ℕ; zero; suc)
import Data.Nat.Properties as ℕP
open import Data.Integer as ℤ using (+_)
import Data.Integer.Properties as ℤP
open import Data.Rational
open import Data.Rational.Properties
open import Level using (0ℓ)
open import Relation.Binary.Bundles using (Setoid)
open import Relation.Binary.Structures using (IsEquivalence; IsPreorder)
open import Relation.Binary.PropositionalEquality
import Data.Rational.Solver as ℚS

open import UnitFraction
open import QLemmas

infix  4 _≈_ _≤ℝ_
infixl 6 _+ℝ_ _⊔ℝ_
infixr 7 _·ℝ_
infix  8 -ℝ_

------------------------------------------------------------------------
-- The type

record ℝ : Set where
  constructor mkℝ
  field
    seq : ℕ → ℚ
    reg : ∀ m n → ∣ seq m - seq n ∣ ≤ u m + u n

open ℝ public

------------------------------------------------------------------------
-- Arithmetic facts used for the moduli

private
  open ℚS.+-*-Solver

  uu-nonneg : ∀ m n → 0ℚ ≤ u m + u n
  uu-nonneg m n = ≤-trans (u-nonneg m) (≤-addʳ (u-nonneg n))

  six : ∀ t → 6 × t ≡ t + (t + (t + (t + (t + t))))
  six t = cong (λ z → t + (t + (t + (t + (t + z))))) (+-identityʳ t)

  swap : ∀ a b → (a + b) + (a + b) ≡ (a + a) + (b + b)
  swap = solve 2 (λ a b → (a :+ b) :+ (a :+ b) := (a :+ a) :+ (b :+ b)) refl

  halve2 : ∀ m n → (u (h m) + u (h n)) + (u (h m) + u (h n)) ≡ u m + u n
  halve2 m n = trans (swap (u (h m)) (u (h n))) (cong₂ _+_ (u-half m) (u-half n))

  shuffle-≈′ : ∀ a b → (a + b) + ((b + b) + ((b + b) + (b + a)))
                     ≡ (a + a) + (b + (b + (b + (b + (b + b)))))
  shuffle-≈′ = solve 2 (λ a b → (a :+ b) :+ ((b :+ b) :+ ((b :+ b) :+ (b :+ a)))
                             := (a :+ a) :+ (b :+ (b :+ (b :+ (b :+ (b :+ b)))))) refl

  shuffle-≈ : ∀ a b → (a + b) + ((b + b) + ((b + b) + (b + a))) ≡ (a + a) + 6 × b
  shuffle-≈ a b = trans (shuffle-≈′ a b) (cong (λ w → (a + a) + w) (sym (six b)))

  shuffle-≤′ : ∀ c a b → c + ((b + a) + ((b + b) + ((b + b) + (a + b))))
                       ≡ (c + (a + a)) + (b + (b + (b + (b + (b + b)))))
  shuffle-≤′ = solve 3 (λ c a b → c :+ ((b :+ a) :+ ((b :+ b) :+ ((b :+ b) :+ (a :+ b))))
                               := (c :+ (a :+ a)) :+ (b :+ (b :+ (b :+ (b :+ (b :+ b)))))) refl

  shuffle-≤ : ∀ c a b → c + ((b + a) + ((b + b) + ((b + b) + (a + b)))) ≡ (c + (a + a)) + 6 × b
  shuffle-≤ c a b = trans (shuffle-≤′ c a b) (cong (λ w → (c + (a + a)) + w) (sym (six b)))

------------------------------------------------------------------------
-- Equality

_≈_ : ℝ → ℝ → Set
x ≈ y = ∀ n → ∣ seq x n - seq y n ∣ ≤ u n + u n

≈-refl : ∀ {x} → x ≈ x
≈-refl {x} n = subst (_≤ (u n + u n)) (sym (dist-self (seq x n))) (uu-nonneg n n)

≈-sym : ∀ {x y} → x ≈ y → y ≈ x
≈-sym {x} {y} e n = subst (_≤ (u n + u n)) (dist-sym (seq x n) (seq y n)) (e n)

-- For every m, ∣ x n - z n ∣ ≤ 2·u n + 6·u m; the Archimedean lemma
-- removes the 6·u m.
≈-trans : ∀ {x y z} → x ≈ y → y ≈ z → x ≈ z
≈-trans {x} {y} {z} xy yz n = arch-le× 6 λ m →
  ≤-trans (dist-tri4 (seq x n) (seq x m) (seq y m) (seq z m) (seq z n))
  (≤-trans (+-mono-≤ (reg x n m) (+-mono-≤ (xy m) (+-mono-≤ (yz m) (reg z m n))))
           (≤-reflexive (shuffle-≈ (u n) (u m))))

≈-isEquivalence : IsEquivalence _≈_
≈-isEquivalence = record
  { refl  = λ {x} → ≈-refl {x}
  ; sym   = λ {x} {y} → ≈-sym {x} {y}
  ; trans = λ {x} {y} {z} → ≈-trans {x} {y} {z}
  }

ℝ-setoid : Setoid 0ℓ 0ℓ
ℝ-setoid = record { Carrier = ℝ ; _≈_ = _≈_ ; isEquivalence = ≈-isEquivalence }

------------------------------------------------------------------------
-- Embedding of the rationals

ι : ℚ → ℝ
ι q = mkℝ (λ _ → q) (λ m n → subst (_≤ (u m + u n)) (sym (dist-self q)) (uu-nonneg m n))

------------------------------------------------------------------------
-- Operations, each with its modulus

-- Addition reads both arguments at index h n = 2n+1, so that the two
-- moduli u (h n) add up to u n.
_+ℝ_ : ℝ → ℝ → ℝ
x +ℝ y = mkℝ (λ n → seq x (h n) + seq y (h n)) λ m n →
  ≤-trans (dist-+ (seq x (h m)) (seq y (h m)) (seq x (h n)) (seq y (h n)))
  (≤-trans (+-mono-≤ (reg x (h m) (h n)) (reg y (h m) (h n)))
           (≤-reflexive (halve2 m n)))

-ℝ_ : ℝ → ℝ
-ℝ x = mkℝ (λ n → - seq x n) λ m n →
  subst (_≤ (u m + u n)) (sym (dist-neg (seq x m) (seq x n))) (reg x m n)

∣_∣ℝ : ℝ → ℝ
∣ x ∣ℝ = mkℝ (λ n → ∣ seq x n ∣) λ m n → ≤-trans (dist-∣∣ (seq x m) (seq x n)) (reg x m n)

_⊔ℝ_ : ℝ → ℝ → ℝ
x ⊔ℝ y = mkℝ (λ n → seq x n ⊔ seq y n) λ m n →
  dist-⊔ {seq x m} {seq y m} {seq x n} {seq y n} {u m + u n} (reg x m n) (reg y m n)

-- Multiplication by a rational q. With B = ∣ numerator q ∣ we have
-- ∣ q ∣ ≤ B, and q · x reads x at index hⁱ B n, where 2^B copies of
-- u (hⁱ B n) make u n; since B ≤ 2^B the modulus closes.
bound : ℚ → ℕ
bound q = ℤ.∣ ↥ q ∣

∣q∣≤bound : ∀ q → ∣ q ∣ ≤ ℕ→ℚ (bound q)
∣q∣≤bound (mkℚ n d c) =
  *≤* (subst₂ ℤ._≤_ (ℤP.pos-* a 1) (ℤP.pos-* a (suc d))
                    (ℤ.+≤+ (ℕP.*-monoʳ-≤ a (ℕ.s≤s ℕ.z≤n))))
  where a = ℤ.∣ n ∣

private
  g : ℚ → ℕ → ℕ
  g q = hⁱ (bound q)

  scale-le : ∀ q m n d → d ≤ u (g q m) + u (g q n) → ∣ q ∣ * d ≤ u m + u n
  scale-le q m n d d≤ = begin
    ∣ q ∣ * d                           ≤⟨ *-monoˡ-≤-nonNeg ∣ q ∣ {{∣-∣-nonNeg q}} d≤ ⟩
    ∣ q ∣ * (u gm + u gn)               ≤⟨ *-monoʳ-≤-nonNeg (u gm + u gn) {{nonNegative (uu-nonneg gm gn)}} (∣q∣≤bound q) ⟩
    ℕ→ℚ B * (u gm + u gn)               ≡⟨ sym (×-as-* B (u gm + u gn)) ⟩
    B × (u gm + u gn)                   ≡⟨ ×-distrib B (u gm) (u gn) ⟩
    B × u gm + B × u gn                 ≤⟨ +-mono-≤ (×-mono (u gm) (u-nonneg gm) (n≤2^n B))
                                                    (×-mono (u gn) (u-nonneg gn) (n≤2^n B)) ⟩
    (2 ℕ.^ B) × u gm + (2 ℕ.^ B) × u gn ≡⟨ cong₂ _+_ (×-half B m) (×-half B n) ⟩
    u m + u n                           ∎
    where
      open ≤-Reasoning
      B  = bound q
      gm = g q m
      gn = g q n

_·ℝ_ : ℚ → ℝ → ℝ
q ·ℝ x = mkℝ (λ n → q * seq x (g q n)) λ m n →
  subst (_≤ (u m + u n)) (sym (dist-scale q (seq x (g q m)) (seq x (g q n))))
        (scale-le q m n _ (reg x (g q m) (g q n)))

------------------------------------------------------------------------
-- Order

_≤ℝ_ : ℝ → ℝ → Set
x ≤ℝ y = ∀ n → seq x n ≤ seq y n + (u n + u n)

≤ℝ-refl : ∀ {x} → x ≤ℝ x
≤ℝ-refl n = ≤-addʳ (uu-nonneg n n)

≤ℝ-trans : ∀ {x y z} → x ≤ℝ y → y ≤ℝ z → x ≤ℝ z
≤ℝ-trans {x} {y} {z} xy yz n = arch-le× 6 λ m →
  let s1 = ≤+-trans {seq x n} {seq x m} {seq y m} {u n + u m} {u m + u m}
                    (dist⇒≤ {seq x n} {seq x m} (reg x n m)) (xy m)
      s2 = ≤+-trans {seq x n} {seq y m} {seq z m} {(u m + u m) + (u n + u m)} {u m + u m}
                    s1 (yz m)
      s3 = ≤+-trans {seq x n} {seq z m} {seq z n}
                    {(u m + u m) + ((u m + u m) + (u n + u m))} {u m + u n}
                    s2 (dist⇒≤ {seq z m} {seq z n} (reg z m n))
  in ≤-trans s3 (≤-reflexive (shuffle-≤ (seq z n) (u n) (u m)))

≈⇒≤ℝ : ∀ {x y} → x ≈ y → x ≤ℝ y
≈⇒≤ℝ {x} {y} e n = dist⇒≤ {seq x n} {seq y n} {u n + u n} (e n)

≤ℝ-antisym : ∀ {x y} → x ≤ℝ y → y ≤ℝ x → x ≈ y
≤ℝ-antisym {x} {y} xy yx n = ≤⇒dist {seq x n} {seq y n} {u n + u n} (xy n) (yx n)

≤ℝ-respˡ-≈ : ∀ {x x′ y} → x ≈ x′ → x ≤ℝ y → x′ ≤ℝ y
≤ℝ-respˡ-≈ {x} {x′} {y} e le = ≤ℝ-trans {x′} {x} {y} (≈⇒≤ℝ {x′} {x} (≈-sym {x} {x′} e)) le

≤ℝ-respʳ-≈ : ∀ {x y y′} → y ≈ y′ → x ≤ℝ y → x ≤ℝ y′
≤ℝ-respʳ-≈ {x} {y} {y′} e le = ≤ℝ-trans {x} {y} {y′} le (≈⇒≤ℝ {y} {y′} e)

≤ℝ-isPreorder : IsPreorder _≈_ _≤ℝ_
≤ℝ-isPreorder = record
  { isEquivalence = ≈-isEquivalence
  ; reflexive     = λ {x} {y} → ≈⇒≤ℝ {x} {y}
  ; trans         = λ {x} {y} {z} → ≤ℝ-trans {x} {y} {z}
  }

------------------------------------------------------------------------
-- Triangle inequality

∣+∣≤ℝ : ∀ x y → ∣ x +ℝ y ∣ℝ ≤ℝ ∣ x ∣ℝ +ℝ ∣ y ∣ℝ
∣+∣≤ℝ x y n = ≤-trans (∣p+q∣≤∣p∣+∣q∣ (seq x (h n)) (seq y (h n))) (≤-addʳ (uu-nonneg n n))

------------------------------------------------------------------------
-- Every operation respects ≈

ι-cong : ∀ {p q} → p ≡ q → ι p ≈ ι q
ι-cong {p} refl = ≈-refl {ι p}

+ℝ-cong : ∀ {x x′ y y′} → x ≈ x′ → y ≈ y′ → x +ℝ y ≈ x′ +ℝ y′
+ℝ-cong {x} {x′} {y} {y′} ex ey n =
  ≤-trans (dist-+ (seq x (h n)) (seq y (h n)) (seq x′ (h n)) (seq y′ (h n)))
  (≤-trans (+-mono-≤ (ex (h n)) (ey (h n))) (≤-reflexive (halve2 n n)))

-ℝ-cong : ∀ {x x′} → x ≈ x′ → -ℝ x ≈ -ℝ x′
-ℝ-cong {x} {x′} e n = subst (_≤ (u n + u n)) (sym (dist-neg (seq x n) (seq x′ n))) (e n)

∣∣ℝ-cong : ∀ {x x′} → x ≈ x′ → ∣ x ∣ℝ ≈ ∣ x′ ∣ℝ
∣∣ℝ-cong {x} {x′} e n = ≤-trans (dist-∣∣ (seq x n) (seq x′ n)) (e n)

⊔ℝ-cong : ∀ {x x′ y y′} → x ≈ x′ → y ≈ y′ → x ⊔ℝ y ≈ x′ ⊔ℝ y′
⊔ℝ-cong {x} {x′} {y} {y′} ex ey n =
  dist-⊔ {seq x n} {seq y n} {seq x′ n} {seq y′ n} {u n + u n} (ex n) (ey n)

·ℝ-cong : ∀ q {x x′} → x ≈ x′ → q ·ℝ x ≈ q ·ℝ x′
·ℝ-cong q {x} {x′} e n =
  subst (_≤ (u n + u n)) (sym (dist-scale q (seq x (g q n)) (seq x′ (g q n))))
        (scale-le q n n _ (e (g q n)))

------------------------------------------------------------------------
-- The M0 statement, one ASCII name per theorem. These are the names the
-- proof ledger (verification/proof-ledger.jsonl, row constructive-reals)
-- records, and the statements a Rocq or Lean leg is reconciled against.

equality-is-equivalence : IsEquivalence _≈_
equality-is-equivalence = ≈-isEquivalence

order-is-preorder : IsPreorder _≈_ _≤ℝ_
order-is-preorder = ≤ℝ-isPreorder

order-antisymmetric : ∀ {x y} → x ≤ℝ y → y ≤ℝ x → x ≈ y
order-antisymmetric {x} {y} = ≤ℝ-antisym {x} {y}

triangle-inequality : ∀ x y → ∣ x +ℝ y ∣ℝ ≤ℝ ∣ x ∣ℝ +ℝ ∣ y ∣ℝ
triangle-inequality = ∣+∣≤ℝ

add-respects-equality : ∀ {x x′ y y′} → x ≈ x′ → y ≈ y′ → x +ℝ y ≈ x′ +ℝ y′
add-respects-equality {x} {x′} {y} {y′} = +ℝ-cong {x} {x′} {y} {y′}

neg-respects-equality : ∀ {x x′} → x ≈ x′ → -ℝ x ≈ -ℝ x′
neg-respects-equality {x} {x′} = -ℝ-cong {x} {x′}

abs-respects-equality : ∀ {x x′} → x ≈ x′ → ∣ x ∣ℝ ≈ ∣ x′ ∣ℝ
abs-respects-equality {x} {x′} = ∣∣ℝ-cong {x} {x′}

max-respects-equality : ∀ {x x′ y y′} → x ≈ x′ → y ≈ y′ → x ⊔ℝ y ≈ x′ ⊔ℝ y′
max-respects-equality {x} {x′} {y} {y′} = ⊔ℝ-cong {x} {x′} {y} {y′}

scale-respects-equality : ∀ q {x x′} → x ≈ x′ → q ·ℝ x ≈ q ·ℝ x′
scale-respects-equality = ·ℝ-cong
