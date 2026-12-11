From Stdlib Require Import ZArith Lia.
From compcert Require Import Maps Integers AST Values Memory Ctypes Cop Clight Clightdefs.
Local Open Scope Z_scope.

Definition fits_i32 z := Int.min_signed <= z <= Int.max_signed.

(* P describes initialized temporaries and path conditions for an input.
   The contract quantifies over every matching environment and memory. *)
Record CheckedI32 {A : Type} (P : A -> temp_env -> Prop) (value : A -> Z) := {
  code : expr;
  code_type : typeof code = tint;
  value_fits : forall x le, P x le -> fits_i32 (value x);
  evaluates : forall x le, P x le -> forall ge e m,
    eval_expr ge e le m code (Vint (Int.repr (value x)))
}.
Arguments code {_ _ _} _.
Arguments code_type {_ _ _} _.
Arguments value_fits {_ _ _} _ _ _ _.
Arguments evaluates {_ _ _} _ _ _ _ _ _ _.

Section Constructors.
Context {A : Type} {P : A -> temp_env -> Prop}.

Definition checked_temp id value
    (bound : forall x le, P x le -> fits_i32 (value x))
    (initialized : forall x le, P x le -> PTree.get id le = Some (Vint (Int.repr (value x)))) :
    CheckedI32 P value.
Proof.
  refine {| code := Etempvar id tint; value_fits := bound |}; [reflexivity|].
  intros. apply eval_Etempvar. eauto.
Defined.

Definition checked_literal z (bound : fits_i32 z) : CheckedI32 P (fun _ => z).
Proof.
  refine {| code := Econst_int (Int.repr z) tint |}; intros; [reflexivity|exact bound|constructor].
Defined.

Lemma signed_division_guard x y (X : fits_i32 x) (Y : fits_i32 y)
    (nonzero : y <> 0) (safe : x <> Int.min_signed \/ y <> -1) :
  (Int.eq (Int.repr y) Int.zero ||
   Int.eq (Int.repr x) (Int.repr Int.min_signed) && Int.eq (Int.repr y) Int.mone)%bool = false.
Proof.
  assert (reps : forall a b, fits_i32 a -> fits_i32 b -> a <> b -> Int.eq (Int.repr a) (Int.repr b) = false).
  { intros a b Ha Hb D. apply Int.eq_false. intro E. apply (f_equal Int.signed) in E.
    rewrite !Int.signed_repr in E by assumption. contradiction. }
  assert (nz : Int.eq (Int.repr y) Int.zero = false) by (apply reps; [exact Y|split; vm_compute; congruence|exact nonzero]).
  rewrite nz. destruct safe as [L|R].
  - rewrite (reps x Int.min_signed X) by (exact L || (split; vm_compute; congruence)). reflexivity.
  - unfold Int.mone. rewrite (reps y (-1) Y) by (exact R || (split; vm_compute; congruence)).
    apply Bool.andb_false_r.
Qed.

Lemma signed_rem ce x y m (X : fits_i32 x) (Y : fits_i32 y)
    (nonzero : y <> 0) (safe : x <> Int.min_signed \/ y <> -1) :
  sem_binary_operation ce Omod (Vint (Int.repr x)) tint (Vint (Int.repr y)) tint m =
    Some (Vint (Int.repr (Z.rem x y))).
Proof.
  change ((if (Int.eq (Int.repr y) Int.zero ||
    Int.eq (Int.repr x) (Int.repr Int.min_signed) && Int.eq (Int.repr y) Int.mone)%bool
    then None else Some (Vint (Int.mods (Int.repr x) (Int.repr y)))) = Some (Vint (Int.repr (Z.rem x y)))).
  rewrite (signed_division_guard x y X Y nonzero safe).
  unfold Int.mods. rewrite !Int.signed_repr by assumption. reflexivity.
Qed.

Definition checked_rem {left right} (l : CheckedI32 P left) (r : CheckedI32 P right)
    (defined : forall x le, P x le ->
      right x <> 0 /\ (left x <> Int.min_signed \/ right x <> -1)) :
    CheckedI32 P (fun x => Z.rem (left x) (right x)).
Proof.
  refine {| code := Ebinop Omod (code l) (code r) tint |}; [reflexivity| |].
  { intros x le H. destruct (defined x le H) as [NZ _].
    pose proof (Z.rem_bound_abs (left x) (right x) NZ) as R.
    pose proof (value_fits r x le H) as B.
    change (-2147483648 <= right x <= 2147483647) in B.
    change (-2147483648 <= Z.rem (left x) (right x) <= 2147483647). lia. }
  intros x le H ge e m. eapply eval_Ebinop; [exact (evaluates l _ _ H _ _ _) |exact (evaluates r _ _ H _ _ _)|].
  rewrite !code_type. destruct (defined x le H) as [NZ D].
  apply signed_rem; eauto using value_fits.
Defined.

Definition checked_as {v w} (term : CheckedI32 P v)
    (same : forall x le, P x le -> v x = w x) : CheckedI32 P w.
Proof.
  refine {| code := code term; code_type := code_type term |};
    intros x le H; rewrite <- (same x le H); eauto using value_fits, evaluates.
Defined.
End Constructors.
