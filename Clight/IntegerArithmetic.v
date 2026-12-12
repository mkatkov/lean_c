From Stdlib Require Import ZArith.
From compcert Require Import Integers Values Memory Ctypes Cop Clight.
From LeanCProof Require Import I32Model IntegerModel IntegerValues Execution.
Local Open Scope Z_scope.

Definition ringOperator op := match op with
  | sumOp => Oadd | differenceOp => Osub | productOp => Omul end.

Local Lemma add_class a b : classify_add (intType a) (intType b) = add_default.
Proof. destruct a,b; reflexivity. Qed.
Local Lemma sub_class a b : classify_sub (intType a) (intType b) = sub_default.
Proof. destruct a,b; reflexivity. Qed.

Local Definition intClass k := match k with
  | s64 => bin_case_l Signed | u64 => bin_case_l Unsigned
  | u32 => bin_case_i Unsigned | _ => bin_case_i Signed end.
Local Lemma common_class a b :
  classify_binarith (intType a) (intType b) = intClass (commonInt a b).
Proof. destruct a,b; reflexivity. Qed.
Local Lemma common_promoted a b : promoteInt (commonInt a b) = commonInt a b.
Proof. destruct a,b; reflexivity. Qed.

Local Lemma finish_promoted k v z (P : promoteInt k = k) (D : finishInt k v = Some z) :
  inRange k z /\ intValue k v = intValue k z.
Proof.
  destruct k; try discriminate; cbn [finishInt] in D;
    first [apply checkInt_some in D as [-> R]; split; [exact R|reflexivity]
          |injection D as <-; split; [apply convert_range|]; cbn [intValue]; f_equal;
            lazymatch goal with
            | |- Int.repr _ = _ => apply Int.eqm_samerepr; exact (convert_congruent u32 v)
            | |- Int64.repr _ = _ => apply Int64.eqm_samerepr; exact (convert_congruent u64 v)
            end].
Qed.

Local Lemma ring_machine op k x y
    (P : promoteInt k = k) (X : inRange k x) (Y : inRange k y) :
  match intClass k, intValue k x, intValue k y with
  | bin_case_i _, Vint l, Vint r => Some (Vint (match op with
      | sumOp => Int.add l r | differenceOp => Int.sub l r | productOp => Int.mul l r end))
  | bin_case_l _, Vlong l, Vlong r => Some (Vlong (match op with
      | sumOp => Int64.add l r | differenceOp => Int64.sub l r | productOp => Int64.mul l r end))
  | _, _, _ => None
  end = Some (intValue k (ringValue op x y)).
Proof.
  pose proof (observe_repr k _ X) as RX. pose proof (observe_repr k _ Y) as RY.
  destruct k; try discriminate; cbn [observeInt intValue] in RX, RY;
    injection RX as RX; injection RY as RY; destruct op; cbn [intClass intValue ringValue];
    first [rewrite Int.add_signed, RX, RY |rewrite Int.sub_signed, RX, RY |rewrite Int.mul_signed, RX, RY
          |unfold Int.add, Int.sub, Int.mul; rewrite RX, RY
          |rewrite Int64.add_signed, RX, RY |rewrite Int64.sub_signed, RX, RY |rewrite Int64.mul_signed, RX, RY
          |unfold Int64.add, Int64.sub, Int64.mul; rewrite RX, RY]; reflexivity.
Qed.

Theorem ring_operation_correct ce m op a b x y z
    (X : inRange a x) (Y : inRange b y) (D : ringAt op (commonInt a b) x y = Some z) :
  inRange (commonInt a b) z /\
  sem_binary_operation ce (ringOperator op) (intValue a x) (intType a) (intValue b y) (intType b) m =
    Some (intValue (commonInt a b) z).
Proof.
  set (k := commonInt a b) in *. pose proof (common_promoted a b) as P. fold k in P.
  destruct (finish_promoted _ _ _ P D) as [R V]. split; [exact R|]. rewrite <- V.
  destruct (usual_conversion_values a b x y m X Y) as [_ [CA CB]]. fold k in CA, CB.
  pose proof (ring_machine op k _ _ P (convert_range k x) (convert_range k y)) as H.
  destruct op; cbn [ringOperator sem_binary_operation]; unfold sem_add, sem_sub, sem_mul;
    try rewrite add_class; try rewrite sub_class; unfold sem_binarith;
    rewrite CA, CB, common_class; fold k;
    destruct k; try discriminate; exact H.
Qed.

Theorem ring_expression_correct ge e le m op a b left right x y z
    (TL : typeof left = intType a) (TR : typeof right = intType b)
    (X : inRange a x) (Y : inRange b y)
    (L : eval_expr ge e le m left (intValue a x)) (R : eval_expr ge e le m right (intValue b y))
    (D : ringAt op (commonInt a b) x y = Some z) :
  let k := commonInt a b in
  let ast := Ebinop (ringOperator op) left right (intType k) in
  typeof ast = intType k /\ inRange k z /\
    forall v, eval_expr ge e le m ast v <-> v = intValue k z.
Proof.
  destruct (ring_operation_correct ge m op a b x y z X Y D) as [B S].
  split; [reflexivity|]. split; [exact B|].
  assert (E : eval_expr ge e le m (Ebinop (ringOperator op) left right (intType (commonInt a b)))
    (intValue (commonInt a b) z)).
  { eapply eval_Ebinop; [exact L|exact R|]. rewrite TL, TR. exact S. }
  intro v. split; [intro V; exact (proj1 (evaluation_unique ge e le m) _ _ V _ E)|intros ->; exact E].
Qed.
