(* SPDX-License-Identifier: MPL-2.0 *)
(* Negative control: rocqchk must list this axiom. *)
(* DO NOT FIX: a deliberate known-bad sample for deploy/proofs/Containerfile. *)
Axiom anything : forall A : Prop, A.

Lemma uses_it : False.
Proof. apply anything. Qed.
