(* Qocq: the meaning of Quint's builtins in the shallow embedding.
   Licence: AGPL-3.0-or-later.
   Why: one address for a fidelity question (requirements section 6.6).
   Compile with the library root mapped: rocq compile -Q lib "" quint_semantics.v *)

From Stdlib Require Import ZArith Lia List Bool.
Import ListNotations.
Open Scope Z_scope.

(* Membership is the only set operation the subset carries (D-10). *)
Definition quint_mem {A : Type} (x : A) (l : list A) : Prop := In x l.

Lemma quint_mem_iff :
  forall (A : Type) (x : A) (l : list A), quint_mem x l <-> In x l.
Proof. intros. reflexivity. Qed.

(* A bool-context membership decision: the assignment and condition positions
   take a bool, the propositional positions take quint_mem. *)
Definition quint_mem_b {A : Type} (eqb : A -> A -> bool) (x : A) (l : list A) : bool :=
  existsb (eqb x) l.

(* Equality on the two scalar domains the subset emits natively. *)
Definition quint_eqb_Z (a b : Z) : bool := Z.eqb a b.
Definition quint_eqb_bool (a b : bool) : bool := Bool.eqb a b.

(* The boolean connectives Quint writes for expressions. *)
Definition quint_and (a b : bool) : bool := andb a b.
Definition quint_or (a b : bool) : bool := orb a b.
Definition quint_not (a : bool) : bool := negb a.
Definition quint_impl (a b : bool) : bool := implb a b.
Definition quint_iff (a b : bool) : bool := Bool.eqb a b.

(* The integer bounds check the subset uses for a guarded map read. *)
Definition quint_in_range (x lo hi : Z) : bool := Z.leb lo x && Z.leb x hi.
