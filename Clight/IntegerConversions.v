From Stdlib Require Import ZArith Lia.
From compcert Require Import Coqlib Maps Zbits Integers Values Memory Ctypes Cop Clight Clightdefs.
From LeanCProof Require Import I32Model IntegerModel Execution.
Local Open Scope Z_scope.

From LeanCProof Require IntegerValues.
Include IntegerValues.
From LeanCProof Require Import IntegerArithmetic IntegerDivision IntegerBitwise IntegerComparison IntegerShift.

Definition integerMatches (lookup : N -> option (IntKind * Z)) (le : temp_env) :=
  forall i k z, lookup i = Some (k, z) -> PTree.get (N.succ_pos i) le = Some (intValue k z).

Definition intConstant k z :=
  match k with
  | s64 | u64 => Econst_long (Int64.repr z) (intType k)
  | _ => Econst_int (Int.repr z) (intType k)
  end.
Fixpoint lowerInteger t :=
  match t with
  | intLit k z => intConstant k z | intSlot k i => Etempvar (N.succ_pos i) (intType k)
  | intRing op l r => Ebinop (ringOperator op) (lowerInteger l) (lowerInteger r)
      (intType (commonInt (integerKind l) (integerKind r)))
  | intDiv op l r => Ebinop (divisionOperator op) (lowerInteger l) (lowerInteger r)
      (intType (commonInt (integerKind l) (integerKind r)))
  | intUnary op a => Eunop (unaryOperator op) (lowerInteger a)
      (intType (unaryResultKind op (promoteInt (integerKind a))))
  | intBit op l r => Ebinop (bitOperator op) (lowerInteger l) (lowerInteger r)
      (intType (commonInt (integerKind l) (integerKind r)))
  | intCompare op l r => Ebinop (comparisonOperator op) (lowerInteger l) (lowerInteger r) (intType s32)
  | intShift op l r => Ebinop (shiftOperator op) (lowerInteger l) (lowerInteger r)
      (intType (promoteInt (integerKind l)))
  | intCast k a => Ecast (lowerInteger a) (intType k)
  end.

Lemma lowerInteger_type t : typeof (lowerInteger t) = intType (integerKind t).
Proof. destruct t as [k| | | | | | | |]; [destruct k| | | | | | | |]; reflexivity. Qed.

Theorem lowerInteger_correct t lookup le (M : integerMatches lookup le) ge e m z
    (D : intMeaning lookup t = Some z) :
  inRange (integerKind t) z /\ eval_expr ge e le m (lowerInteger t) (intValue (integerKind t) z).
Proof.
  revert z D. induction t as [k v|k i|k a IH|op l IL r IR|op l IL r IR|op a IH|op l IL r IR|op l IL r IR|op l IL r IR]; intros z D.
  - apply checkInt_some in D as [-> R]. split; [exact R|]. destruct k; constructor.
  - cbn [intMeaning] in D. destruct (lookup i) as [[j v]|] eqn:L; [|discriminate].
    change ((if sameN (kindNumber k) (kindNumber j) then checkInt k v else None) = Some z) in D.
    destruct (sameN (kindNumber k) (kindNumber j)) eqn:K; [|discriminate].
    assert (k = j) by (destruct k, j; congruence || discriminate). subst j.
    apply checkInt_some in D as [-> R]. split; [exact R|]. apply eval_Etempvar. exact (M _ _ _ L).
  - cbn [intMeaning] in D. destruct (intMeaning lookup a) as [v|] eqn:E; inversion D; subst.
    destruct (IH v eq_refl) as [R V]. split; [apply convert_range|].
    eapply eval_Ecast; [exact V|]. rewrite lowerInteger_type. apply int_cast_value, R.
  - cbn [intMeaning] in D. destruct (intMeaning lookup l) as [x|], (intMeaning lookup r) as [y|];
      try discriminate. destruct (IL x eq_refl) as [X EL]. destruct (IR y eq_refl) as [Y ER].
    destruct (ring_expression_correct ge e le m op _ _ _ _ x y z (lowerInteger_type l)
      (lowerInteger_type r) X Y EL ER D) as [_ [B E]].
    split; [exact B|]. apply E. reflexivity.
  - cbn [intMeaning] in D. destruct (intMeaning lookup l) as [x|], (intMeaning lookup r) as [y|];
      try discriminate. destruct (IL x eq_refl) as [X EL]. destruct (IR y eq_refl) as [Y ER].
    destruct (division_operation_correct ge m op _ _ x y z X Y D) as [B S]. split; [exact B|].
    eapply eval_Ebinop; [exact EL|exact ER|]. rewrite !lowerInteger_type. exact S.
  - cbn [intMeaning] in D. destruct (intMeaning lookup a) as [x|]; [|discriminate].
    destruct (IH x eq_refl) as [X E].
    destruct (unary_operation_correct m op _ _ _ X D) as [B S]. split; [exact B|].
    eapply eval_Eunop; [exact E|]. rewrite lowerInteger_type. exact S.
  - cbn [intMeaning] in D. destruct (intMeaning lookup l) as [x|], (intMeaning lookup r) as [y|];
      inversion D; subst. destruct (IL x eq_refl) as [X EL]. destruct (IR y eq_refl) as [Y ER].
    split; [apply convert_range|]. eapply eval_Ebinop; [exact EL|exact ER|].
    rewrite !lowerInteger_type. apply bit_operation_correct; assumption.
  - cbn [intMeaning] in D. destruct (intMeaning lookup l) as [x|], (intMeaning lookup r) as [y|];
      inversion D; subst. destruct (IL x eq_refl) as [X EL]. destruct (IR y eq_refl) as [Y ER].
    split; [apply truth_range|]. eapply eval_Ebinop; [exact EL|exact ER|].
    rewrite !lowerInteger_type. apply comparison_correct; assumption.
  - cbn [intMeaning] in D. destruct (intMeaning lookup l) as [x|], (intMeaning lookup r) as [n|];
      try discriminate. destruct (IL x eq_refl) as [X EL]. destruct (IR n eq_refl) as [_ ER].
    destruct (shift_operation_correct ge m op _ (integerKind r) x n z X D) as [B S].
    split; [exact B|]. eapply eval_Ebinop; [exact EL|exact ER|]. rewrite !lowerInteger_type. exact S.
Qed.

Definition IntegerWordCorrect w k (ast : expr) :=
  typeof ast = intType k /\ forall lookup le, integerMatches lookup le -> forall ge e m z,
    intWordValue lookup w = Some z -> inRange k z /\
    forall v, eval_expr ge e le m ast v <-> v = intValue k z.

Theorem intWord_correct w t (D : decodeInt w = Some t) :
    IntegerWordCorrect w (integerKind t) (lowerInteger t).
Proof.
  split; [apply lowerInteger_type|]. intros lookup le M ge e m z H.
  unfold intWordValue in H. rewrite D in H.
  destruct (lowerInteger_correct _ _ _ M ge e m z H) as [R E]. split; [exact R|].
  intro v. split; [intro V; exact (proj1 (evaluation_unique ge e le m) _ _ V _ E)|intros ->; exact E].
Qed.

Local Definition certifyDecodedInteger w d (D : decodeInt w = d) :
  option { p : IntKind * expr | IntegerWordCorrect w (fst p) (snd p) } :=
  match d as result return decodeInt w = result -> _ with
  | Some t => fun D => Some (exist _ (integerKind t, lowerInteger t) (intWord_correct w t D))
  | None => fun _ => None
  end D.

Definition certifyIntegerWord w := certifyDecodedInteger w (decodeInt w) eq_refl.

Theorem certifyIntegerWord_exact w :
  option_map (@proj1_sig _ _) (certifyIntegerWord w) =
  option_map (fun t => (integerKind t, lowerInteger t)) (decodeInt w).
Proof.
  assert (project : forall d (D : decodeInt w = d),
    option_map (@proj1_sig _ _) (certifyDecodedInteger w d D) =
    option_map (fun t => (integerKind t, lowerInteger t)) d).
  { intros [t|] D; reflexivity. } apply project.
Qed.

(* Application-level entry point. Its client proves source definedness for
   every input in P; the constructor discharges every Clight evaluation. *)
Definition checkedInteger {A} (P : A -> temp_env -> Prop) (value : A -> Z)
    w t (syntax : decodeInt w = Some t) (bindings : A -> N -> option (IntKind * Z))
    (initialized : forall x le, P x le -> integerMatches (bindings x) le)
    (defined : forall x le, P x le -> intWordValue (bindings x) w = Some (value x)) :
    { ast : expr | typeof ast = intType (integerKind t) /\ forall x le, P x le ->
      forall ge e m, inRange (integerKind t) (value x) /\
      forall v, eval_expr ge e le m ast v <-> v = intValue (integerKind t) (value x) }.
Proof.
  destruct (intWord_correct w t syntax) as [T V].
  exists (lowerInteger t). split; [exact T|]. intros x le H ge e m.
  exact (V (bindings x) le (initialized x le H) ge e m (value x) (defined x le H)).
Defined.
