-- SPDX-License-Identifier: MPL-2.0
-- Negative control: `#print axioms` must report sorryAx.
-- DO NOT FIX: a deliberate known-bad sample for deploy/proofs/Containerfile.
theorem BadSorry.uses_sorry : False := sorry

#print axioms BadSorry.uses_sorry
