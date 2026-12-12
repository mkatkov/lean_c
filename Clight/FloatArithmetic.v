From Stdlib Require Import ZArith SpecFloat Lia.
From Flocq Require Import Core BinarySingleNaN Binary.
From compcert Require Import Coqlib Integers Floats Values Ctypes Cop Clight.
From LeanCProof Require Import I32Model IntegerModel IntegerValues IntegerArithmetic FloatModel
  FloatLiteral FloatInteger FloatExpr FloatToInteger FloatFormat.
Local Open Scope Z_scope.

Local Lemma quiet_single sp : classifyFull (B2FF 24 128 (proj1_sig (quiet_nan_32 sp))) =
    quietClass binary32 (fst sp) (Zpos (snd sp)).
Proof. destruct sp as [s p]. cbn [quiet_nan_32 proj1_sig B2FF classifyFull quietClass fst snd]. now rewrite quiet32. Qed.
Local Lemma quiet_double sp : classifyFull (B2FF 53 1024 (proj1_sig (quiet_nan_64 sp))) =
    quietClass binary64 (fst sp) (Zpos (snd sp)).
Proof. destruct sp as [s p]. cbn [quiet_nan_64 proj1_sig B2FF classifyFull quietClass fst snd]. now rewrite quiet64. Qed.

Local Lemma binary_nan_single x y : classifyFull (B2FF 24 128 (proj1_sig (Float32.binop_nan x y))) =
    binaryNaN binary32 (classifyFull (B2FF 24 128 x)) (classifyFull (B2FF 24 128 y)).
Proof.
  unfold Float32.binop_nan. rewrite quiet_single.
  destruct x as [sx|sx|sx px Hx|sx mx ex Hx], y as [sy|sy|sy py Hy|sy my ey Hy]; try reflexivity;
    cbv [Float32.cons_pl Archi.choose_nan_32 Archi.choose_nan B2FF classifyFull binaryNaN
         hasQuietBit naturalBits payloadBit quietBitNumber N.testbit Z.to_N both boolNot];
    try destruct (Pos.testbit px 22); try destruct (Pos.testbit py 22); reflexivity.
Qed.
Local Lemma binary_nan_double x y : classifyFull (B2FF 53 1024 (proj1_sig (Float.binop_nan x y))) =
    binaryNaN binary64 (classifyFull (B2FF 53 1024 x)) (classifyFull (B2FF 53 1024 y)).
Proof.
  unfold Float.binop_nan. rewrite quiet_double.
  destruct x as [sx|sx|sx px Hx|sx mx ex Hx], y as [sy|sy|sy py Hy|sy my ey Hy]; try reflexivity;
    cbv [Float.cons_pl Archi.choose_nan_64 Archi.choose_nan B2FF classifyFull binaryNaN
         hasQuietBit naturalBits payloadBit quietBitNumber N.testbit Z.to_N both boolNot];
    try destruct (Pos.testbit px 51); try destruct (Pos.testbit py 51); reflexivity.
Qed.

Local Lemma class_lift prec emax nan f (F : @BinarySingleNaN.is_nan prec emax f = false) :
    classifyFull (B2FF _ _ (BSN2B prec emax nan f)) =
    classifyFull (SF2FF (@BinarySingleNaN.B2SF _ _ f)).
Proof. destruct f; try reflexivity; discriminate. Qed.

Local Lemma aligned_mantissa s p e base (L : base <= e) :
    cond_Zopp s (Zpos (fst (shl_align p e base))) = alignedMantissa s (Zpos p) e base.
Proof.
  unfold alignedMantissa, signMagnitude, cond_Zopp, zmul, zsub. rewrite shiftScale_power by lia.
  unfold shl_align. destruct (base - e) as [|d|d] eqn:D; [|lia|]; cbn [fst].
  - replace (e - base) with 0 by lia. rewrite Z.mul_1_r. reflexivity.
  - rewrite iter_double. replace (e - base) with (Zpos d) by lia. reflexivity.
Qed.

Local Lemma normalize_sum fmt nan z e hp he :
    classifyFull (B2FF _ _ (BSN2B _ _ nan (@BinarySingleNaN.binary_normalize
      (floatPrecision fmt) (floatMaxExponent fmt) hp he mode_NE z e false))) = normalizedSum fmt z e.
Proof.
  rewrite class_lift by apply is_nan_binary_normalize.
  destruct z as [|p|p]; [reflexivity| |]; cbn [BinarySingleNaN.binary_normalize];
    rewrite B2SF_SF2B; apply round_positive.
Qed.

Local Lemma finite_sum fmt nan sx mx ex sy my ey hp he :
    classifyFull (B2FF _ _ (BSN2B _ _ nan (@BinarySingleNaN.binary_normalize
      (floatPrecision fmt) (floatMaxExponent fmt) hp he mode_NE
      (Fplus_naive sx mx ex sy my ey (Z.min ex ey)) (Z.min ex ey) false))) =
    addFiniteAt fmt sx (Zpos mx) ex sy (Zpos my) ey (Z.min ex ey).
Proof.
  rewrite normalize_sum. unfold addFiniteAt, Fplus_naive.
  rewrite !aligned_mantissa by (apply Z.le_min_l || apply Z.le_min_r). reflexivity.
Qed.

Local Lemma finite_product fmt nan sx mx ex bx sy my ey by_ :
    let p := floatPrecision fmt in let em := floatMaxExponent fmt in
    forall hp he,
    classifyFull (B2FF p em (BSN2B p em nan
      (@BinarySingleNaN.Bmult p em hp he mode_NE
        (@BinarySingleNaN.B754_finite p em sx mx ex bx) (@BinarySingleNaN.B754_finite p em sy my ey by_)))) =
    roundAligned fmt (xorb sx sy) (Zpos mx * Zpos my) (ex + ey).
Proof.
  cbn zeta. intros hp he.
  pose proof (aligned_correct fmt (xorb sx sy) (Zpos (mx * my)) (ex + ey) ltac:(lia)) as A.
  cbn [BinarySingleNaN.Bmult].
  match goal with |- context [@BinarySingleNaN.SF2B _ _ ?sf ?H] =>
    assert (V : @BinarySingleNaN.is_nan _ _ (@BinarySingleNaN.SF2B _ _ sf H) = false);
    [rewrite is_nan_SF2B; destruct sf eqn:F; try reflexivity;
     unfold roundAligned, roundShift, normalizeCarry, fitCarry, fitDyadic in A;
     repeat match type of A with context [if ?b then _ else _] => destruct b end; discriminate
    |rewrite class_lift by exact V; rewrite B2SF_SF2B; exact A] end.
Qed.

Local Lemma sum_class fmt hp he nan x y :
    let p := floatPrecision fmt in let em := floatMaxExponent fmt in
    classifyFull (B2FF p em (Bplus p em hp he nan mode_NE x y)) =
    addClasses fmt (classifyFull (B2FF p em (proj1_sig (nan x y))))
      (classifyFull (B2FF p em x)) (classifyFull (B2FF p em y)).
Proof.
  cbn zeta. destruct x as [sx|sx|sx px Hx|sx mx ex Hx], y as [sy|sy|sy py Hy|sy my ey Hy];
    try solve [destruct sx, sy; cbn [Bplus BinarySingleNaN.Bplus B2BSN BSN2B Bool.eqb negb];
      try rewrite build_nan_correct; reflexivity].
  apply finite_sum.
Qed.
Local Lemma difference_class fmt hp he nan x y :
    let p := floatPrecision fmt in let em := floatMaxExponent fmt in
    classifyFull (B2FF p em (Bminus p em hp he nan mode_NE x y)) =
    addClasses fmt (classifyFull (B2FF p em (proj1_sig (nan x y))))
      (classifyFull (B2FF p em x)) (negClass (classifyFull (B2FF p em y))).
Proof.
  cbn zeta. destruct x as [sx|sx|sx px Hx|sx mx ex Hx], y as [sy|sy|sy py Hy|sy my ey Hy];
    try solve [destruct sx, sy; cbn [Bminus BinarySingleNaN.Bminus B2BSN BSN2B Bool.eqb negb];
      try rewrite build_nan_correct; reflexivity].
  apply finite_sum.
Qed.
Local Lemma product_class fmt hp he nan x y :
    let p := floatPrecision fmt in let em := floatMaxExponent fmt in
    classifyFull (B2FF p em (Bmult p em hp he nan mode_NE x y)) =
    multiplyClasses fmt (classifyFull (B2FF p em (proj1_sig (nan x y))))
      (classifyFull (B2FF p em x)) (classifyFull (B2FF p em y)).
Proof.
  cbn zeta. destruct x as [sx|sx|sx px Hx|sx mx ex Hx], y as [sy|sy|sy py Hy|sy my ey Hy];
    try solve [cbn [Bmult BinarySingleNaN.Bmult B2BSN BSN2B]; try rewrite build_nan_correct; reflexivity].
  apply finite_product.
Qed.

Local Definition singleRing op := match op with
  | sumOp => Float32.add | differenceOp => Float32.sub | productOp => Float32.mul end.
Local Definition doubleRing op := match op with
  | sumOp => Float.add | differenceOp => Float.sub | productOp => Float.mul end.
Local Transparent Float32.add Float32.sub Float32.mul Float.add Float.sub Float.mul.
Local Lemma single_ring_class op x y : classifyFull (B2FF 24 128 (singleRing op x y)) =
    ringClasses op binary32 (classifyFull (B2FF 24 128 x)) (classifyFull (B2FF 24 128 y)).
Proof.
  destruct op; cbn [ringClasses singleRing]; rewrite <- binary_nan_single;
    [apply (sum_class binary32)|apply (difference_class binary32)|apply (product_class binary32)].
Qed.
Local Lemma double_ring_class op x y : classifyFull (B2FF 53 1024 (doubleRing op x y)) =
    ringClasses op binary64 (classifyFull (B2FF 53 1024 x)) (classifyFull (B2FF 53 1024 y)).
Proof.
  destruct op; cbn [ringClasses doubleRing]; rewrite <- binary_nan_double;
    [apply (sum_class binary64)|apply (difference_class binary64)|apply (product_class binary64)].
Qed.

Theorem float_ring_correct ce m op fmt x y ox oy (X : observesFloat fmt x ox) (Y : observesFloat fmt y oy) :
    exists u, sem_binary_operation ce (ringOperator op) x (floatType fmt) y (floatType fmt) m = Some u /\
              observesFloat fmt u (floatRing op fmt ox oy).
Proof.
  destruct fmt, x; try (destruct ox; discriminate || contradiction);
    destruct y; try (destruct oy; discriminate || contradiction).
  - exists (Vsingle (singleRing op f f0)). split; [destruct op; reflexivity|].
    cbn [floatRing observesFloat observeFloat]. rewrite (observation_single _ _ X), (observation_single _ _ Y),
      <- single_ring_class, encode_single. reflexivity.
  - exists (Vfloat (doubleRing op f f0)). split; [destruct op; reflexivity|].
    cbn [floatRing observesFloat observeFloat]. rewrite (observation_double _ _ X), (observation_double _ _ Y),
      <- double_ring_class, encode_double. reflexivity.
Qed.

Theorem float_ring_formats ce m op a b x y ox oy (X : observesFloat a x ox) (Y : observesFloat b y oy) :
    exists u, sem_binary_operation ce (ringOperator op) x (floatType a) y (floatType b) m = Some u /\
              observesFloat (commonFloatFormat a b) u (floatRingFormats op a b ox oy).
Proof.
  destruct a,b.
  - exact (float_ring_correct ce m op _ _ _ _ _ X Y).
  - destruct x; try (destruct ox; discriminate || contradiction).
    destruct y; try (destruct oy; discriminate || contradiction).
    destruct (float_ring_correct ce m op _ _ _ _ _ (widened_single _ _ X) Y) as [u [S R]].
    exists u. split; [destruct op; exact S|exact R].
  - destruct x; try (destruct ox; discriminate || contradiction).
    destruct y; try (destruct oy; discriminate || contradiction).
    destruct (float_ring_correct ce m op _ _ _ _ _ X (widened_single _ _ Y)) as [u [S R]].
    exists u. split; [destruct op; exact S|exact R].
  - exact (float_ring_correct ce m op _ _ _ _ _ X Y).
Qed.
