{-# OPTIONS --safe --without-K --cubical-compatible #-}
-- SPDX-License-Identifier: MPL-2.0
-- Spike: the unit fraction u n = 1/(n+1) and the four facts M0 needs.
module UnitFraction where

open import Data.Nat as ℕ using (ℕ; zero; suc; z≤n; s≤s)
import Data.Nat.Properties as ℕP
open import Data.Nat.Coprimality using (1-coprimeTo)
open import Data.Integer as ℤ using (ℤ; +_; +[1+_])
import Data.Integer.Properties as ℤP
open import Data.Rational
open import Data.Rational.Properties
open import Data.Product using (∃; _,_)
open import Relation.Binary.PropositionalEquality

u : ℕ → ℚ
u n = mkℚ+ 1 (suc n) (1-coprimeTo (suc n))

u-pos : ∀ n → 0ℚ < u n
u-pos n = positive⁻¹ (u n)

u-antitone : ∀ {m n} → m ℕ.≤ n → u n ≤ u m
u-antitone {m} {n} m≤n = *≤* (subst₂ ℤ._≤_ (sym (ℤP.*-identityˡ (+ suc m))) (sym (ℤP.*-identityˡ (+ suc n))) (ℤ.+≤+ (s≤s m≤n)))

u-arch : ∀ ε → .{{Positive ε}} → ∃ λ n → u n < ε
u-arch (mkℚ +[1+ p ] q _) = suc q , *<* (subst₂ ℤ._<_ (sym (ℤP.*-identityˡ (+ suc q))) (ℤP.pos-* (suc p) (suc (suc q))) (ℤ.+<+ (ℕP.m≤n*m (suc (suc q)) (suc p))))

-- Halving: two copies of u (2n+1) make u n.
h : ℕ → ℕ
h n = suc (n ℕ.+ n)

private
  open import Data.Rational.Unnormalised as ℚᵘ using (ℚᵘ; mkℚᵘ; *≡*)
  import Data.Rational.Unnormalised.Properties as ℚᵘP
  import Data.Nat.Solver as ℕS

  half-ℕ : ∀ n → (1 ℕ.* suc (h n) ℕ.+ 1 ℕ.* suc (h n)) ℕ.* suc n ≡ 1 ℕ.* (suc (h n) ℕ.* suc (h n))
  half-ℕ = solve 1 (λ n → (con 1 :* (con 2 :+ (n :+ n)) :+ con 1 :* (con 2 :+ (n :+ n))) :* (con 1 :+ n)
                       := con 1 :* ((con 2 :+ (n :+ n)) :* (con 2 :+ (n :+ n)))) refl
    where open ℕS.+-*-Solver

u-half : ∀ n → u (h n) + u (h n) ≡ u n
u-half n = toℚᵘ-injective (ℚᵘP.≃-trans (toℚᵘ-homo-+ (u (h n)) (u (h n))) (*≡* eq))
  where
  k = h n
  eq : (+ 1 ℤ.* + suc k ℤ.+ + 1 ℤ.* + suc k) ℤ.* + suc n ≡ + 1 ℤ.* + (suc k ℕ.* suc k)
  eq = begin
    (+ 1 ℤ.* + suc k ℤ.+ + 1 ℤ.* + suc k) ℤ.* + suc n
      ≡⟨ cong (λ z → (z ℤ.+ z) ℤ.* + suc n) (sym (ℤP.pos-* 1 (suc k))) ⟩
    (+ (1 ℕ.* suc k) ℤ.+ + (1 ℕ.* suc k)) ℤ.* + suc n
      ≡⟨ cong (ℤ._* + suc n) (sym (ℤP.pos-+ (1 ℕ.* suc k) (1 ℕ.* suc k))) ⟩
    + (1 ℕ.* suc k ℕ.+ 1 ℕ.* suc k) ℤ.* + suc n
      ≡⟨ sym (ℤP.pos-* (1 ℕ.* suc k ℕ.+ 1 ℕ.* suc k) (suc n)) ⟩
    + ((1 ℕ.* suc k ℕ.+ 1 ℕ.* suc k) ℕ.* suc n)
      ≡⟨ cong +_ (half-ℕ n) ⟩
    + (1 ℕ.* (suc k ℕ.* suc k))
      ≡⟨ ℤP.pos-* 1 (suc k ℕ.* suc k) ⟩
    + 1 ℤ.* + (suc k ℕ.* suc k) ∎
    where open ≡-Reasoning

------------------------------------------------------------------------
-- k copies of a rational, and iterated halving

open import Data.Sum using (inj₁; inj₂)
open import Relation.Binary.Definitions using (tri<; tri≈; tri>)
open import Data.Empty using (⊥-elim)
import Data.Rational.Solver as ℚS

infixr 8 _×_
_×_ : ℕ → ℚ → ℚ
zero  × q = 0ℚ
suc k × q = q + k × q

×-+ : ∀ a b q → (a ℕ.+ b) × q ≡ a × q + b × q
×-+ zero    b q = sym (+-identityˡ (b × q))
×-+ (suc a) b q rewrite ×-+ a b q = sym (+-assoc q (a × q) (b × q))

×-mono : ∀ {k k′} q → 0ℚ ≤ q → k ℕ.≤ k′ → k × q ≤ k′ × q
×-mono {zero}  {zero}   q 0≤q _ = ≤-refl
×-mono {zero}  {suc k′} q 0≤q _ = ≤-trans (≤-reflexive (sym (+-identityˡ 0ℚ))) (+-mono-≤ 0≤q (×-mono {zero} {k′} q 0≤q z≤n))
×-mono {suc k} {zero}   q 0≤q ()
×-mono {suc k} {suc k′} q 0≤q k≤k′ = +-monoʳ-≤ q (×-mono q 0≤q (ℕ.s≤s⁻¹ k≤k′))

hⁱ : ℕ → ℕ → ℕ
hⁱ zero    m = m
hⁱ (suc j) m = hⁱ j (h m)

×-half : ∀ j m → (2 ℕ.^ j) × u (hⁱ j m) ≡ u m
×-half zero    m = +-identityʳ (u m)
×-half (suc j) m = begin
  (2 ℕ.^ j ℕ.+ (2 ℕ.^ j ℕ.+ 0)) × u (hⁱ j (h m))
    ≡⟨ ×-+ (2 ℕ.^ j) (2 ℕ.^ j ℕ.+ 0) (u (hⁱ j (h m))) ⟩
  (2 ℕ.^ j) × u (hⁱ j (h m)) + (2 ℕ.^ j ℕ.+ 0) × u (hⁱ j (h m))
    ≡⟨ cong₂ _+_ (×-half j (h m)) (trans (×-+ (2 ℕ.^ j) 0 (u (hⁱ j (h m)))) (trans (cong (_+ 0ℚ) (×-half j (h m))) (+-identityʳ (u (h m))))) ⟩
  u (h m) + u (h m)
    ≡⟨ u-half m ⟩
  u m ∎
  where open ≡-Reasoning

n≤2^n : ∀ n → n ℕ.≤ 2 ℕ.^ n
n≤2^n zero    = z≤n
n≤2^n (suc n) = ℕP.+-mono-≤ (ℕP.m^n>0 2 n) (ℕP.≤-trans (n≤2^n n) (ℕP.m≤m+n (2 ℕ.^ n) 0))

u-nonneg : ∀ n → 0ℚ ≤ u n
u-nonneg n = <⇒≤ (u-pos n)

------------------------------------------------------------------------
-- The Archimedean lemma: a rational below b + k·u m for every m is at
-- most b.

q<p⇒0<p-q : ∀ {p q} → q < p → 0ℚ < p - q
q<p⇒0<p-q {p} {q} q<p = <-≤-trans (≤-<-trans (≤-reflexive (sym (+-inverseʳ q))) (+-monoˡ-< (- q) q<p)) ≤-refl

arch-le : ∀ {a b} → (∀ m → a ≤ b + u m) → a ≤ b
arch-le {a} {b} bound with <-cmp a b
... | tri< a<b _ _ = <⇒≤ a<b
... | tri≈ _ a≡b _ = ≤-reflexive a≡b
... | tri> _ _ b<a = ⊥-elim (<-irrefl refl a<a)
  where
  ε = a - b
  instance
    ε-pos : Positive ε
    ε-pos = positive (q<p⇒0<p-q b<a)
  n = Data.Product.proj₁ (u-arch ε)
  a<a : a < a
  a<a = ≤-<-trans (bound n) (<-≤-trans (+-monoʳ-< b (Data.Product.proj₂ (u-arch ε)))
          (≤-reflexive (b+[a-b]≡a a b)))
    where
    open ℚS.+-*-Solver
    b+[a-b]≡a : ∀ a b → b + (a - b) ≡ a
    b+[a-b]≡a = solve 2 (λ a b → b :+ (a :- b) := a) refl

arch-le× : ∀ k {a b} → (∀ m → a ≤ b + k × u m) → a ≤ b
arch-le× k {a} {b} bound = arch-le λ m → begin
  a                                 ≤⟨ bound (hⁱ k m) ⟩
  b + k × u (hⁱ k m)                ≤⟨ +-monoʳ-≤ b (×-mono (u (hⁱ k m)) (u-nonneg _) (n≤2^n k)) ⟩
  b + (2 ℕ.^ k) × u (hⁱ k m)        ≡⟨ cong (λ z → b + z) (×-half k m) ⟩
  b + u m                           ∎
  where open ≤-Reasoning

------------------------------------------------------------------------
-- Natural numbers as rationals, and k copies as multiplication

import Data.Nat.Coprimality as C
import Data.Integer.Solver as ℤS

ℕ→ℚ : ℕ → ℚ
ℕ→ℚ k = mkℚ+ k 1 (C.sym (1-coprimeTo k))

import Data.Rational.Unnormalised.Properties as ℚᵘP′

ℕ→ℚ-suc : ∀ k → ℕ→ℚ (suc k) ≡ 1ℚ + ℕ→ℚ k
ℕ→ℚ-suc k = toℚᵘ-injective (ℚᵘP′.≃-sym (ℚᵘP′.≃-trans (toℚᵘ-homo-+ 1ℚ (ℕ→ℚ k)) (ℚᵘ.*≡* eq)))
  where
  eq : (+ 1 ℤ.* + 1 ℤ.+ + k ℤ.* + 1) ℤ.* + 1 ≡ + suc k ℤ.* + 1
  eq = solve 1 (λ k → (con (+ 1) :* con (+ 1) :+ k :* con (+ 1)) :* con (+ 1) := (con (+ 1) :+ k) :* con (+ 1)) refl (+ k)
    where open ℤS.+-*-Solver

×-as-* : ∀ k t → k × t ≡ ℕ→ℚ k * t
×-as-* zero    t = sym (*-zeroˡ t)
×-as-* (suc k) t = begin
  t + k × t              ≡⟨ cong (λ z → t + z) (×-as-* k t) ⟩
  t + ℕ→ℚ k * t          ≡⟨ cong (λ z → z + ℕ→ℚ k * t) (sym (*-identityˡ t)) ⟩
  1ℚ * t + ℕ→ℚ k * t     ≡⟨ sym (*-distribʳ-+ t 1ℚ (ℕ→ℚ k)) ⟩
  (1ℚ + ℕ→ℚ k) * t       ≡⟨ cong (_* t) (sym (ℕ→ℚ-suc k)) ⟩
  ℕ→ℚ (suc k) * t        ∎
  where open ≡-Reasoning

×-distrib : ∀ k a b → k × (a + b) ≡ k × a + k × b
×-distrib k a b = begin
  k × (a + b)               ≡⟨ ×-as-* k (a + b) ⟩
  ℕ→ℚ k * (a + b)           ≡⟨ *-distribˡ-+ (ℕ→ℚ k) a b ⟩
  ℕ→ℚ k * a + ℕ→ℚ k * b     ≡⟨ cong₂ _+_ (sym (×-as-* k a)) (sym (×-as-* k b)) ⟩
  k × a + k × b             ∎
  where open ≡-Reasoning
