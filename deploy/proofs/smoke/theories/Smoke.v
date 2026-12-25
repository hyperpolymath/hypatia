(* SPDX-License-Identifier: MPL-2.0 *)
(* Image smoke test: the Stdlib rationals and lra load, and rocqchk can
   report the axioms of a checked library (none here). *)
From Stdlib Require Import QArith Qabs Lqa.

Lemma q_triangle (a b : Q) : Qabs (a + b) <= Qabs a + Qabs b.
Proof. apply Qabs_triangle. Qed.

Lemma q_lra (a b : Q) : a <= b -> a + 1 <= b + 1.
Proof. intros; lra. Qed.
