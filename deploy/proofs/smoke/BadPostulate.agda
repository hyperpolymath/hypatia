-- SPDX-License-Identifier: MPL-2.0
-- Negative control: --safe must reject this postulate.
{-# OPTIONS --without-K --cubical-compatible #-}
module BadPostulate where

postulate
  anything : (A : Set) → A
