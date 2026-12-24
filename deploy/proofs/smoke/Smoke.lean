-- SPDX-License-Identifier: MPL-2.0
-- Image smoke test: core Rat is present and `#print axioms` reports what a
-- theorem uses. No Mathlib (PROOF-POLICY section 2).
namespace Smoke

theorem rat_add_comm (a b : Rat) : a + b = b + a := Rat.add_comm a b

theorem nat_add_zero (n : Nat) : n + 0 = n := rfl

end Smoke

#print axioms Smoke.rat_add_comm
#print axioms Smoke.nat_add_zero
