-- SPDX-License-Identifier: MPL-2.0
-- Negative control: --safe must reject this postulate.
-- DO NOT FIX: a deliberate known-bad sample for deploy/proofs/Containerfile.
{-# OPTIONS --without-K --cubical-compatible #-}
module BadPostulate where

postulate
  anything : (A : Set) → A
