(* SPDX-License-Identifier: MPL-2.0 *)
(* Negative control: rocqchk must list this axiom. *)
Axiom anything : forall A : Prop, A.

Lemma uses_it : False.
Proof. apply anything. Qed.
