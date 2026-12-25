-- SPDX-License-Identifier: MPL-2.0
-- Image smoke test: agda-stdlib rationals resolve and check under the
-- strict profile (PROOF-POLICY section 2.1).
{-# OPTIONS --safe --without-K --cubical-compatible #-}
module Smoke where

open import Data.Rational using (ℚ; _+_; 0ℚ)
open import Data.Rational.Properties using (+-identityʳ)
open import Relation.Binary.PropositionalEquality using (_≡_)

add-zero : (q : ℚ) → q + 0ℚ ≡ q
add-zero = +-identityʳ
