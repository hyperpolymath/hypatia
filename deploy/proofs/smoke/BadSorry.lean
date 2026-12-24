-- SPDX-License-Identifier: MPL-2.0
-- Negative control: `#print axioms` must report sorryAx.
theorem BadSorry.uses_sorry : False := sorry

#print axioms BadSorry.uses_sorry
