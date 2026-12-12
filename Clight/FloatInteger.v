From Stdlib Require Import Reals SpecFloat ZArith Lia Psatz.
From Flocq Require Import Core BinarySingleNaN Binary.
From compcert Require Import Integers Floats IEEE754_extra Values Memory Ctypes Cop Clight Clightdefs.
From LeanCProof Require Import I32Model IntegerModel IntegerConversions Execution FloatModel FloatLiteral.
Local Open Scope Z_scope.

(* Relate the executable quotient/remainder tie rule to Flocq's real rounding. *)
Lemma nearest_division z d (D : 0 < d) :
    ZnearestE (IZR z / IZR d) = nearestQuotient (z / d) (z mod d) d.
Proof.
  pose proof (Z.div_mod z d ltac:(lia)) as A.
  pose proof (Z.mod_pos_bound z d D) as B.
  set (q := z / d) in *. set (r := z mod d) in *.
  set (x := (IZR z / IZR d)%R).
  assert (P : (0 < IZR d)%R) by (apply IZR_lt; lia).
  assert (M : (x * IZR d = IZR d * IZR q + IZR r)%R).
  { unfold x. replace (IZR z / IZR d * IZR d)%R with (IZR z) by (field; lra).
    exact (eq_trans (f_equal IZR A) ltac:(rewrite plus_IZR, mult_IZR; reflexivity)). }
  assert (R : (0 <= IZR r < IZR d)%R) by (split; [apply IZR_le|apply IZR_lt]; lia).
  assert (F : Zfloor x = q).
  { apply Zfloor_imp. rewrite plus_IZR. split; [apply Rmult_le_reg_r with (IZR d)|apply Rmult_lt_reg_r with (IZR d)]; nra. }
  assert (C : (0 < IZR r)%R -> Zceil x = q + 1).
  { intro H. apply Zceil_imp. replace (q + 1 - 1) with q by lia. rewrite plus_IZR.
    split; [apply Rmult_lt_reg_r with (IZR d)|apply Rmult_le_reg_r with (IZR d)]; nra. }
  unfold Znearest, nearestQuotient, lessZ, sameZ, zadd, zmod. rewrite F.
  destruct (Z.ltb_spec (r + r) d) as [L|L].
  - rewrite Rcompare_Lt; [reflexivity|].
    apply IZR_lt in L. rewrite plus_IZR in L. apply Rmult_lt_reg_r with (IZR d); nra.
  - destruct (Z.ltb_spec d (r + r)) as [G|G].
    + rewrite Rcompare_Gt; [apply C; apply IZR_lt; lia|].
      apply IZR_lt in G. rewrite plus_IZR in G. apply Rmult_lt_reg_r with (IZR d); nra.
    + assert (E : r + r = d) by lia.
      rewrite Rcompare_Eq.
      * rewrite C by (apply IZR_lt; lia). rewrite Zeven_mod. destruct (q mod 2 =? 0); reflexivity.
      * apply (f_equal IZR) in E. rewrite plus_IZR in E. apply Rmult_eq_reg_r with (IZR d); nra.
Qed.

Local Lemma mag_integer z (NZ : z <> 0) :
    (mag radix2 (IZR z) : Z) = magnitudeLog z + 1.
Proof.
  apply mag_unique. unfold magnitudeLog. rewrite <- abs_IZR.
  replace (Z.log2 (Z.abs z) + 1 - 1) with (Z.log2 (Z.abs z)) by lia.
  pose proof (Z.log2_nonneg (Z.abs z)) as L.
  rewrite <- !IZR_Zpower by lia.
  pose proof (Z.log2_spec (Z.abs z) ltac:(lia)) as [A B].
  split; [apply IZR_le; exact A|apply IZR_lt]. rewrite Z.add_1_r. exact B.
Qed.

Definition floatMaxExponent fmt : Z := match fmt with binary32 => 128 | binary64 => 1024 end.

(* Every source integer is too small to overflow either floating format. *)
Local Lemma integer_bound k fmt z (R : inRange k z) :
    Z.abs z <= 2 ^ floatMaxExponent fmt - 2 ^ (floatMaxExponent fmt - floatPrecision fmt).
Proof.
  assert (B : Z.abs z <= 18446744073709551615)
    by (destruct k; cbv [inRange lowerBound span zneg] in R; lia).
  eapply Z.le_trans; [exact B|]. destruct fmt; vm_compute; discriminate.
Qed.

Local Lemma spacing_power e (H : 0 <= e) :
    shiftScale e = 2 ^ e.
Proof. unfold shiftScale, toZ, powerTwo, naturalBits. rewrite N2Z.inj_pow, Z2N.id by assumption. reflexivity. Qed.

Theorem integer_rounding fmt k z (R : inRange k z) (hp : Prec_gt_0 (floatPrecision fmt))
    (he : Prec_lt_emax (floatPrecision fmt) (floatMaxExponent fmt)) :
    let p := floatPrecision fmt in let e := floatMaxExponent fmt in
    let f := BofZ p e hp he z in
    B2R p e f = IZR (roundInteger fmt z) /\
    is_finite p e f = true /\ Bsign p e f = (z <? 0).
Proof.
  cbv zeta. unfold roundInteger, leZ. destruct (Z.leb_spec (spacingExponent fmt z) 0) as [S|S].
  - apply BofZ_exact. destruct (Z.eq_dec z 0) as [->|NZ].
    + pose proof (Z.pow_nonneg 2 (floatPrecision fmt) ltac:(lia)); lia.
    + unfold spacingExponent, magnitudeLog, zadd, zsub in S.
      assert (B : Z.abs z < 2 ^ floatPrecision fmt)
        by (apply Z.log2_lt_pow2; lia). lia.
  - destruct (BofZ_finite _ _ hp he z (integer_bound k fmt z R)) as [F H].
    split; [rewrite F|exact H].
    assert (NZ : z <> 0) by (intro E; subst; destruct fmt; discriminate S).
    assert (C : cexp radix2 (fexp (floatPrecision fmt) (floatMaxExponent fmt)) (IZR z) = spacingExponent fmt z).
    { unfold cexp, fexp. rewrite (mag_integer z NZ).
      change (Z.max (spacingExponent fmt z) (emin (floatPrecision fmt) (floatMaxExponent fmt)) = spacingExponent fmt z).
      apply Z.max_l. unfold emin. destruct fmt; cbn [floatMaxExponent floatPrecision]; lia. }
    unfold round, scaled_mantissa, F2R. cbn [Fnum Fexp]. rewrite C, bpow_opp.
    rewrite <- IZR_Zpower by lia. unfold roundMultiple, zmul, floorDiv, zmod.
    rewrite spacing_power by lia. rewrite mult_IZR. f_equal.
    f_equal. apply nearest_division. apply Z.pow_pos_nonneg; lia.
Qed.

Definition floatFromInteger fmt z :=
  match fmt with
  | binary32 => Vsingle (BofZ 24 128 eq_refl eq_refl z)
  | binary64 => Vfloat (BofZ 53 1024 eq_refl eq_refl z)
  end.

Local Transparent Float.of_int Float.of_intu Float.of_long Float.of_longu
  Float32.of_int Float32.of_intu Float32.of_long Float32.of_longu.

Theorem integer_float_cast fmt k z m (R : inRange k z) :
    sem_cast (intValue k z) (intType k) (floatType fmt) m = Some (floatFromInteger fmt z).
Proof.
  pose proof (observe_repr _ _ R) as E. destruct fmt, k;
    cbn [observeInt intValue] in E; injection E as E;
    cbv [sem_cast classify_cast intValue intType floatType floatFromInteger
      tfloat tdouble tschar tuchar
      tshort tushort tint tuint tlong tulong
      cast_int_single cast_int_float cast_long_single cast_long_float
      Float.of_int Float.of_intu Float.of_long Float.of_longu
      Float32.of_int Float32.of_intu Float32.of_long Float32.of_longu];
    rewrite E; reflexivity.
Qed.

Definition finiteIntegerValue fmt v n sign :=
  match fmt, v with
  | binary32, Vsingle f => B2R 24 128 f = IZR n /\ is_finite 24 128 f = true /\ Bsign 24 128 f = sign
  | binary64, Vfloat f => B2R 53 1024 f = IZR n /\ is_finite 53 1024 f = true /\ Bsign 53 1024 f = sign
  | _, _ => False end.

Theorem floatFromInteger_value fmt k z (R : inRange k z) :
    finiteIntegerValue fmt (floatFromInteger fmt z) (roundInteger fmt z) (z <? 0).
Proof. destruct fmt; [exact (integer_rounding binary32 k z R eq_refl eq_refl)|exact (integer_rounding binary64 k z R eq_refl eq_refl)]. Qed.

Theorem integer_float_expression fmt ge e le m ast k z
    (T : typeof ast = intType k) (R : inRange k z)
    (E : eval_expr ge e le m ast (intValue k z)) :
    finiteIntegerValue fmt (floatFromInteger fmt z) (roundInteger fmt z) (z <? 0) /\
    forall v, eval_expr ge e le m (Ecast ast (floatType fmt)) v <-> v = floatFromInteger fmt z.
Proof.
  split; [exact (floatFromInteger_value _ _ _ R)|].
  assert (V : eval_expr ge e le m (Ecast ast (floatType fmt)) (floatFromInteger fmt z)).
  { eapply eval_Ecast; [exact E|]. rewrite T. apply integer_float_cast, R. }
  intro v. split; [intro H; exact (proj1 (evaluation_unique ge e le m) _ _ H _ V)|intros ->; exact V].
Qed.
