From Stdlib Require Import ZArith Lia.
From compcert Require Import Zbits Integers Values Memory Ctypes Cop Clight.
From LeanCProof Require Import I32Model IntegerModel IntegerValues IntegerArithmetic.
Local Open Scope Z_scope.

Definition bitOperator op := match op with bitAnd => Oand | bitOr => Oor | bitXor => Oxor end.
Definition unaryOperator op :=
  match op with opposite => Oneg | complement => Onotint | logicalNot => Onotbool end.

Local Lemma unsigned_bits k x : Z.of_N (unsignedBits k x) = (convertInt k x) mod (span k).
Proof.
  unfold unsignedBits, naturalBits, zmod. rewrite Z2N.id by (apply Z.mod_pos_bound, span_pos).
  apply eqmod_mod_eq; [pose proof (span_pos k); lia|apply convert_congruent].
Qed.

Theorem bit_operation_correct ce m op a b x y (X : inRange a x) (Y : inRange b y) :
  let k := commonInt a b in
  sem_binary_operation ce (bitOperator op) (intValue a x) (intType a) (intValue b y) (intType b) m =
    Some (intValue k (bitAt op k x y)).
Proof.
  cbv zeta. set (k := commonInt a b). pose proof (common_promoted a b) as P. fold k in P.
  destruct (usual_conversion_values a b x y m X Y) as [_ [CA CB]]. fold k in CA, CB.
  unfold bitAt. rewrite <- promoted_repr by exact P.
  destruct op; cbn [bitOperator sem_binary_operation]; unfold sem_and, sem_or, sem_xor, sem_binarith;
    rewrite CA, CB, common_class; fold k; destruct k; try discriminate;
    cbn [intClass intValue]; unfold Int.and, Int.or, Int.xor, Int64.and, Int64.or, Int64.xor;
    cbv [toZ bitValue andBits orBits xorBits];
    first [rewrite N2Z.inj_land |rewrite N2Z.inj_lor |rewrite N2Z.inj_lxor];
    rewrite !unsigned_bits; first [rewrite !Int.unsigned_repr_eq |rewrite !Int64.unsigned_repr_eq]; reflexivity.
Qed.

Local Lemma not32_repr x : Int.not (Int.repr x) = Int.repr (complementValue x).
Proof.
  rewrite Int.not_neg, Int.neg_repr. unfold Int.add, Int.mone.
  apply Int.eqm_samerepr. change (complementValue x) with (-x + (-1)).
  apply Int.eqm_add; apply Int.eqm_sym, Int.eqm_unsigned_repr.
Qed.
Local Lemma not64_repr x : Int64.not (Int64.repr x) = Int64.repr (complementValue x).
Proof.
  rewrite Int64.not_neg, Int64.neg_repr. unfold Int64.add, Int64.mone.
  apply Int64.eqm_samerepr. change (complementValue x) with (-x + (-1)).
  apply Int64.eqm_add; apply Int64.eqm_sym, Int64.eqm_unsigned_repr.
Qed.

(* Used by ! and by statement-level guards over integer temporaries. *)
Theorem integer_bool_val k x m (X : inRange k x) :
  bool_val (intValue k x) (intType k) m = Some (negb (Z.eqb x 0)).
Proof.
  pose proof (observe_repr _ _ X) as H. destruct k; cbn [intValue observeInt] in H; injection H as H;
    lazymatch type of H with
    | ?read (Int.repr _) = _ =>
      change (Some (negb (Int.eq (Int.repr x) (Int.repr 0))) = Some (negb (x =? 0)));
      rewrite (repr_eqb Int.repr read Int.eq Int.eq_spec x 0 H eq_refl)
    | ?read (Int64.repr _) = _ =>
      change (Some (negb (Int64.eq (Int64.repr x) (Int64.repr 0))) = Some (negb (x =? 0)));
      rewrite (repr_eqb Int64.repr read Int64.eq Int64.eq_spec x 0 H eq_refl)
    end; reflexivity.
Qed.

Theorem unary_operation_correct m op a x z (X : inRange a x)
    (D : unaryAt op (promoteInt a) x = Some z) :
  let k := unaryResultKind op (promoteInt a) in
  inRange k z /\ sem_unary_operation (unaryOperator op) (intValue a x) (intType a) m = Some (intValue k z).
Proof.
  assert (P : promoteInt (promoteInt a) = promoteInt a) by (destruct a; reflexivity).
  destruct op; cbn [unaryAt unaryResultKind] in *.
  - destruct (finish_promoted _ _ _ P D) as [R V]. split; [exact R|]. rewrite <- V.
    destruct a;
      first [change (Some (Vint (Int.neg (Int.repr x))) = Some (Vint (Int.repr (-x)))); rewrite Int.neg_repr
            |change (Some (Vlong (Int64.neg (Int64.repr x))) = Some (Vlong (Int64.repr (-x)))); rewrite Int64.neg_repr];
      reflexivity.
  - injection D as <-. split; [apply convert_range|]. rewrite <- promoted_repr by exact P.
    destruct a; first [exact (f_equal (fun i => Some (Vint i)) (not32_repr x))
                      |exact (f_equal (fun i => Some (Vlong i)) (not64_repr x))].
  - injection D as <-. cbn [unaryOperator sem_unary_operation]. unfold sem_notbool.
    rewrite integer_bool_val by exact X. unfold truthInt, zeroZ. destruct (x =? 0); split;
      try reflexivity; cbv [inRange lowerBound span zneg]; lia.
Qed.
