From Stdlib Require Import ZArith Lia String.
From compcert Require Import Maps Integers AST Values Memory Ctypes Cop Clight Clightdefs.
From LeanCProof Require Import I32Model CertifiedExpr Execution.
Local Open Scope Z_scope.
Local Notation iv z := (Vint (Int.repr z)).

Definition targetOp op := chooseOp op Oadd Osub Omul Odiv Omod.
Definition tempId := N.succ_pos.
Definition lower := foldTree (fun i => Etempvar (tempId i) tint)
  (fun z => Econst_int (Int.repr z) tint) (fun a => Eunop Oneg a tint)
  (fun op l r => Ebinop (targetOp op) l r tint).

Lemma lower_type t : typeof (lower t) = tint.
Proof. destruct t; reflexivity. Qed.

Definition matches (lookup : N -> option Z) (le : temp_env) :=
  forall i z, lookup i = Some z -> PTree.get (tempId i) le = Some (iv z).

Lemma checked_some x z : checked x = Some z <-> x = z /\ fits_i32 z.
Proof.
  unfold checked, both, leZ, zneg. change (Z.opp 2147483648) with (-2147483648).
  unfold fits_i32. change Int.min_signed with (-2147483648). change Int.max_signed with 2147483647.
  destruct ((-2147483648 <=? x) && (x <=? 2147483647))%bool eqn:E.
  - apply Bool.andb_true_iff in E. rewrite !Z.leb_le in E. split; intuition congruence.
  - apply Bool.andb_false_iff in E. rewrite !Z.leb_gt in E. split; [discriminate|intros [-> B]; lia].
Qed.

Lemma division_some x y result z : division x y result = Some z ->
  result = z /\ fits_i32 z /\ y <> 0 /\ (x <> Int.min_signed \/ y <> -1).
Proof.
  unfold division, zeroZ, zquot. destruct (Z.eqb y 0) eqn:E; [discriminate|apply Z.eqb_neq in E].
  destruct (checked (Z.quot x y)) eqn:Q; [|discriminate].
  apply checked_some in Q. cbn [bind1]. rewrite checked_some. intros [-> B]. split; [reflexivity|]. split; [exact B|]. split; [exact E|].
  destruct (Z.eq_dec x Int.min_signed), (Z.eq_dec y (-1)); subst; try tauto.
  destruct Q as [<- R]. change (-2147483648 <= 2147483648 <= 2147483647) in R. lia.
Qed.

Lemma binary_correct ce m op x y z (X : fits_i32 x) (Y : fits_i32 y)
    (D : applyOp op x y = Some z) :
  fits_i32 z /\ sem_binary_operation ce (targetOp op) (iv x) tint (iv y) tint m = Some (iv z).
Proof.
  destruct op; cbn [applyOp chooseOp] in D.
  - apply checked_some in D as [<- B]. split; [exact B|].
    change (Some (Vint (Int.add (Int.repr x) (Int.repr y))) = Some (iv (x + y))).
    rewrite Int.add_signed, !Int.signed_repr by assumption. reflexivity.
  - apply checked_some in D as [<- B]. split; [exact B|].
    change (Some (Vint (Int.sub (Int.repr x) (Int.repr y))) = Some (iv (x - y))).
    rewrite Int.sub_signed, !Int.signed_repr by assumption. reflexivity.
  - apply checked_some in D as [<- B]. split; [exact B|].
    change (Some (Vint (Int.mul (Int.repr x) (Int.repr y))) = Some (iv (x * y))).
    rewrite Int.mul_signed, !Int.signed_repr by assumption. reflexivity.
  - apply division_some in D as [<- [B [NZ Safe]]]. split; [exact B|].
    change ((if (Int.eq (Int.repr y) Int.zero ||
      Int.eq (Int.repr x) (Int.repr Int.min_signed) && Int.eq (Int.repr y) Int.mone)%bool
      then None else Some (Vint (Int.divs (Int.repr x) (Int.repr y)))) = Some (iv (Z.quot x y))).
    rewrite (signed_division_guard x y X Y NZ Safe). unfold Int.divs.
    rewrite !Int.signed_repr by assumption. reflexivity.
  - apply division_some in D as [<- [B [NZ Safe]]]. split; [exact B|].
    apply signed_rem; assumption.
Qed.

(* Structural induction covers every tree, every input and every CompCert
   global environment, local environment and memory. *)
Theorem lower_correct t lookup le (M : matches lookup le) ge e m z
    (D : meaning lookup t = Some z) :
  fits_i32 z /\ eval_expr ge e le m (lower t) (iv z).
Proof.
  revert z D. induction t as [i | v | a IH | op l L r R]; intros z D.
  - change (bind1 checked (lookup i) = Some z) in D.
    destruct (lookup i) as [v|] eqn:E; [|discriminate].
    apply checked_some in D as [-> B]. split; [exact B|]. apply eval_Etempvar. exact (M i z E).
  - apply checked_some in D as [-> B]. split; [exact B|constructor].
  - change (bind1 checkedNeg (meaning lookup a) = Some z) in D.
    destruct (meaning lookup a) as [x|] eqn:E; [|discriminate].
    apply checked_some in D as [<- B]. destruct (IH x eq_refl) as [X HX].
    split; [exact B|]. eapply eval_Eunop; [exact HX|].
    rewrite lower_type. change (Some (Vint (Int.neg (Int.repr x))) = Some (iv (-x))).
    rewrite Int.neg_repr. reflexivity.
  - change (bind2 (applyOp op) (meaning lookup l) (meaning lookup r) = Some z) in D.
    destruct (meaning lookup l) as [x|], (meaning lookup r) as [y|]; try discriminate.
    destruct (L x eq_refl) as [X HX]. destruct (R y eq_refl) as [Y HY].
    destruct (binary_correct ge m op x y z X Y D) as [B S]. split; [exact B|].
    eapply eval_Ebinop; [exact HX|exact HY|]. rewrite !lower_type. exact S.
Qed.

Definition compileWord (w : string) := option_map lower (decode w).

Definition WordCorrect (w : string) (ast : expr) : Prop :=
  typeof ast = tint /\
  forall lookup le, matches lookup le -> forall ge e m z, wordValue lookup w = Some z ->
    fits_i32 z /\ (forall v, eval_expr ge e le m ast v <-> v = iv z).

(* The AST depends only on the exact input word. Existence and uniqueness
   concern the actual Clight semantics, including in open expressions. *)
Theorem compileWord_correct w t (syntax : decode w = Some t) :
  compileWord w = Some (lower t) /\ WordCorrect w (lower t).
Proof.
  unfold compileWord, WordCorrect, wordValue. rewrite syntax. split; [reflexivity|].
  split; [apply lower_type|]. intros lookup le M ge e m z D.
  destruct (lower_correct t lookup le M ge e m z D) as [B E]. split; [exact B|].
  intros v. split; [intro H; exact (proj1 (evaluation_unique ge e le m) _ _ H _ E)|intros ->; exact E].
Qed.

(* Decoding is independent of runtime inputs. A successful construction
   already contains the all-input proof about its data projection. *)
Local Definition certifyDecoded w d (D : decode w = d) : option { ast : expr | WordCorrect w ast }.
Proof.
  destruct d as [t|].
  - exact (Some (exist _ (lower t) (proj2 (compileWord_correct w t D)))).
  - exact None.
Defined.

Definition certifyWord w := certifyDecoded w (decode w) eq_refl.

Lemma certifyWord_code w :
  option_map (@proj1_sig _ (WordCorrect w)) (certifyWord w) = compileWord w.
Proof.
  assert (code_for : forall d (D : decode w = d),
    option_map (@proj1_sig _ (WordCorrect w)) (certifyDecoded w d D) = option_map lower d).
  { intros [t|] D; reflexivity. }
  apply code_for.
Qed.

Lemma meaning_range t lookup z (D : meaning lookup t = Some z) : fits_i32 z.
Proof.
  destruct t as [i|v|a|op l r].
  - change (bind1 checked (lookup i) = Some z) in D.
    destruct (lookup i); [apply checked_some in D; tauto|discriminate].
  - apply checked_some in D; tauto.
  - change (bind1 checkedNeg (meaning lookup a) = Some z) in D.
    destruct (meaning lookup a); [apply checked_some in D; tauto|discriminate].
  - change (bind2 (applyOp op) (meaning lookup l) (meaning lookup r) = Some z) in D.
    destruct (meaning lookup l), (meaning lookup r); try discriminate.
    destruct op; cbn [bind2 applyOp chooseOp] in D;
      first [apply checked_some in D; tauto | apply division_some in D; tauto].
Qed.

(* Constructor for clients with an application-level input contract. *)
Definition checkedWord {A} {P : A -> temp_env -> Prop} {value : A -> Z}
    w t (syntax : decode w = Some t) (bindings : A -> N -> option Z)
    (initialized : forall x le, P x le -> matches (bindings x) le)
    (defined : forall x le, P x le -> wordValue (bindings x) w = Some (value x)) :
    CheckedI32 P value.
Proof.
  refine {| code := lower t; code_type := lower_type t |}.
  - intros x le H. pose proof (defined x le H) as D. unfold wordValue in D. rewrite syntax in D.
    exact (meaning_range t (bindings x) (value x) D).
  - intros x le H ge e m. pose proof (defined x le H) as D.
    unfold wordValue in D. rewrite syntax in D.
    exact (proj2 (lower_correct t (bindings x) le (initialized x le H) ge e m (value x) D)).
Defined.
