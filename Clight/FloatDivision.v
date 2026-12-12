From Stdlib Require Import ZArith SpecFloat Lia.
From Flocq Require Import Core Round Bracket BinarySingleNaN Binary.
From compcert Require Import Floats Values Ctypes Cop Clight.
From LeanCProof Require Import I32Model IntegerModel FloatModel FloatLiteral FloatInteger FloatExpr
  FloatToInteger FloatFormat FloatArithmetic.
Local Open Scope Z_scope.

Local Lemma fraction_location n r :
    SpecFloat.new_location n r = if r =? 0 then loc_Exact else loc_Inexact ((2*r) ?= n).
Proof.
  unfold SpecFloat.new_location. destruct (Z.even n) eqn:E; [reflexivity|].
  unfold SpecFloat.new_location_odd. destruct (r =? 0); [reflexivity|].
  destruct (Z.compare_spec (2*r) n) as [H|H|H].
  - subst n. rewrite Z.even_mul in E. discriminate.
  - destruct (Z.compare_spec (2*r+1) n); reflexivity || lia.
  - rewrite (proj2 (Z.compare_gt_iff (2*r+1) n) ltac:(lia)). reflexivity.
Qed.

Local Lemma nearest_fraction s q r n (N : 0 < n) :
    choice_mode mode_NE s q (SpecFloat.new_location n r) = nearestQuotient q r n.
Proof.
  rewrite fraction_location. unfold nearestQuotient, choice_mode, round_N, cond_incr, lessZ, sameZ, zmod, zadd.
  destruct (Z.eqb_spec r 0) as [->|NZ].
  - change (0+0) with 0. rewrite (proj2 (Z.ltb_lt _ _) N). reflexivity.
  - replace (2*r) with (r+r) by lia. destruct (Z.compare_spec (r+r) n) as [H|H|H].
    + subst n. rewrite Z.ltb_irrefl, Zeven_mod. destruct (q mod 2 =? 0); reflexivity.
    + rewrite (proj2 (Z.ltb_lt _ _) H). reflexivity.
    + rewrite (proj2 (Z.ltb_ge (r+r) n) ltac:(lia)), (proj2 (Z.ltb_lt n (r+r)) H). reflexivity.
Qed.

Local Lemma shifted_fraction s q r n d (D : 0 < d) (E : Z.even d = true) :
    choice_mode mode_NE s (q / d) (Bracket.new_location d (q mod d) (SpecFloat.new_location n r)) =
      (if zeroZ r then roundedQuotient q d else stickyQuotient q d).
Proof.
  rewrite fraction_location. unfold zeroZ. destruct (r =? 0); [apply nearest_location; assumption|].
  unfold Bracket.new_location. rewrite E. unfold Bracket.new_location_even, stickyQuotient, floorDiv,
    zmod, zmul, zadd, lessZ, choice_mode, round_N, cond_incr.
  destruct (Z.eqb_spec (q mod d) 0) as [->|NZ].
  - change (2*0) with 0. rewrite (proj2 (Z.ltb_lt _ _) D). reflexivity.
  - destruct (Z.compare_spec (2*(q mod d)) d) as [H|H|H].
    + rewrite H, Z.ltb_irrefl. reflexivity.
    + rewrite (proj2 (Z.ltb_lt _ _) H). reflexivity.
    + rewrite (proj2 (Z.ltb_ge (2*(q mod d)) d) ltac:(lia)). reflexivity.
Qed.

Local Lemma quotient_shift fmt s q e r n (Q : 0 <= q) (N : 0 < n) :
  let k := dropCount fmt q e in
  let '(rs, e') := shr_fexp (floatPrecision fmt) (floatMaxExponent fmt) q e (SpecFloat.new_location n r) in
  shr_m rs = q / shiftScale k /\ e' = e + k /\
  choice_mode mode_NE s (shr_m rs) (loc_of_shr_record rs) = chooseQuotient q r n k.
Proof.
  assert (P : Prec_gt_0 (floatPrecision fmt)) by (destruct fmt; reflexivity).
  rewrite shr_fexp_truncate by assumption. unfold truncate. rewrite preferred_correct by exact Q.
  unfold dropCount, maxZ, zsub. set (k := preferredExponent fmt q e - e).
  destruct (Z.ltb_spec 0 k) as [K|K].
  - rewrite Z.max_r by lia. unfold truncate_aux.
    rewrite shr_m_shr_record_of_loc, loc_of_shr_record_of_loc.
    unfold chooseQuotient, zeroZ at 1. rewrite (proj2 (Z.eqb_neq k 0) ltac:(lia)).
    rewrite shiftScale_power by lia. split; [reflexivity|]. split; [reflexivity|].
    apply shifted_fraction; [apply Z.pow_pos_nonneg; lia|rewrite Z.even_pow by lia; reflexivity].
  - rewrite Z.max_l by lia. cbn [chooseQuotient zeroZ Z.eqb].
    rewrite shr_m_shr_record_of_loc, loc_of_shr_record_of_loc.
    change (q = q/1 /\ e = e+0 /\ choice_mode mode_NE s q (SpecFloat.new_location n r) = nearestQuotient q r n).
    split; [now rewrite Z.div_1_r|]. split; [lia|apply nearest_fraction, N].
Qed.

Local Lemma round_division fmt s q r n e (Q : 0 <= q) (N : 0 < n) :
  classifyFull (SF2FF (BinarySingleNaN.binary_round_aux (floatPrecision fmt) (floatMaxExponent fmt)
    mode_NE s q e (SpecFloat.new_location n r))) = quotientRound fmt s q r n e.
Proof.
  unfold BinarySingleNaN.binary_round_aux, quotientRound, quotientCarry.
  pose proof (quotient_shift fmt s q e r n Q N) as A.
  destruct (shr_fexp _ _ q e _) as [rs ex]. destruct A as [V [-> C]]. rewrite C. apply rounded_carry.
  pose proof (le_choice_mode_le mode_NE s (shr_m rs) (loc_of_shr_record rs)) as B.
  rewrite C, V in B. pose proof (scale_positive _ (Z.le_max_l 0 (preferredExponent fmt q e - e))).
  assert (0 <= q / shiftScale (dropCount fmt q e)) by (apply Z.div_pos; [exact Q|exact H]). lia.
Qed.

Local Lemma division_core fmt mx ex my ey :
  let base := quotientExponent fmt (Zpos mx) ex (Zpos my) ey in
  let num := Zpos mx * shiftScale (ex - ey - base) in
  SFdiv_core_binary (floatPrecision fmt) (floatMaxExponent fmt) (Zpos mx) ex (Zpos my) ey =
    (num / Zpos my, base, SpecFloat.new_location (Zpos my) (num mod Zpos my)).
Proof.
  cbn zeta. unfold SFdiv_core_binary. rewrite !Zdigits2_Zdigits, !digits_correct by lia.
  set (base := quotientExponent fmt (Zpos mx) ex (Zpos my) ey).
  match goal with |- context [Z.min ?v (ex-ey)] => replace (Z.min v (ex-ey)) with base by (unfold base; destruct fmt; reflexivity) end.
  assert (K : 0 <= ex - ey - base) by (unfold base, quotientExponent, minZ, zsub; pose proof (Z.le_min_r
    (maxZ (digitsOf (Zpos mx) + ex - (digitsOf (Zpos my) + ey) - floatPrecision fmt) (leastExponent fmt))
    (ex-ey)); lia).
  match goal with |- context [Z.div_eucl ?v _] =>
    replace v with (Zpos mx * shiftScale (ex - ey - base)) end.
  - set (num := Zpos mx * shiftScale (ex - ey - base)).
    unfold Z.div, Z.modulo. destruct (Z.div_eucl num (Zpos my)); reflexivity.
  - rewrite shiftScale_power by lia. destruct (ex - ey - base) as [|p|p]; [lia| |lia].
    rewrite Z.shiftl_mul_pow2 by lia. reflexivity.
Qed.

Local Lemma finite_division fmt nan sx mx ex Hx sy my ey Hy :
    let p := floatPrecision fmt in let em := floatMaxExponent fmt in
    forall hp he,
    classifyFull (B2FF p em (BSN2B p em nan
      (@BinarySingleNaN.Bdiv p em hp he mode_NE
        (@BinarySingleNaN.B754_finite p em sx mx ex Hx) (@BinarySingleNaN.B754_finite p em sy my ey Hy)))) =
    divideFiniteAt fmt (xorb sx sy) (Zpos mx) ex (Zpos my) ey (quotientExponent fmt (Zpos mx) ex (Zpos my) ey).
Proof.
  cbn zeta. intros hp he. cbn [BinarySingleNaN.Bdiv].
  set (base := quotientExponent fmt (Zpos mx) ex (Zpos my) ey).
  set (num := Zpos mx * shiftScale (ex - ey - base)).
  assert (N : 0 <= num).
  { unfold num. apply Z.mul_nonneg_nonneg; [lia|]. unfold shiftScale, toZ; lia. }
  pose proof (round_division fmt (xorb sx sy) (num / Zpos my) (num mod Zpos my) (Zpos my) base
    (Z.div_pos num (Zpos my) N ltac:(lia)) ltac:(lia)) as A.
  pose proof (division_core fmt mx ex my ey) as C. fold base num in C.
  match goal with |- context [@BinarySingleNaN.SF2B _ _ ?sf ?H] =>
    assert (V : BinarySingleNaN.is_nan (@BinarySingleNaN.SF2B _ _ sf H) = false);
    [rewrite is_nan_SF2B; rewrite C; cbn beta iota zeta;
     destruct (BinarySingleNaN.binary_round_aux _ _ _ _ _ _ _) eqn:F; try reflexivity;
     unfold quotientRound, quotientCarry, normalizeCarry, fitCarry, fitDyadic in A;
     repeat match type of A with context [if ?b then _ else _] => destruct b end; discriminate
    |rewrite class_lift by exact V; rewrite B2SF_SF2B, C; exact A] end.
Qed.

Local Lemma division_class fmt hp he nan x y :
  let p := floatPrecision fmt in let em := floatMaxExponent fmt in
  classifyFull (B2FF p em (proj1_sig (nan x y))) =
    binaryNaN fmt (classifyFull (B2FF p em x)) (classifyFull (B2FF p em y)) ->
  classifyFull (B2FF p em (Bdiv p em hp he nan mode_NE x y)) =
    divideClasses fmt (classifyFull (B2FF p em x)) (classifyFull (B2FF p em y)).
Proof.
  cbn zeta. intro N. destruct x as [sx|sx|sx px Hx|sx mx ex Hx], y as [sy|sy|sy py Hy|sy my ey Hy];
    try reflexivity; try solve [cbn [Bdiv BinarySingleNaN.Bdiv B2BSN BSN2B]; rewrite build_nan_correct; exact N].
  apply finite_division.
Qed.

Local Transparent Float.div Float32.div.
Theorem float_division_correct ce m fmt x y ox oy (X : observesFloat fmt x ox) (Y : observesFloat fmt y oy) :
    exists u, sem_binary_operation ce Odiv x (floatType fmt) y (floatType fmt) m = Some u /\
              observesFloat fmt u (floatQuotient fmt ox oy).
Proof.
  destruct fmt, x; try (destruct ox; discriminate || contradiction);
    destruct y; try (destruct oy; discriminate || contradiction); eexists; split; try reflexivity.
  - cbn [floatQuotient observesFloat observeFloat].
    pose proof (division_class binary32 eq_refl eq_refl Float32.binop_nan f f0 (binary_nan_single f f0)) as D.
    cbn [floatPrecision floatMaxExponent] in D.
    rewrite (observation_single _ _ X), (observation_single _ _ Y), <- D, encode_single.
    reflexivity.
  - cbn [floatQuotient observesFloat observeFloat].
    pose proof (division_class binary64 eq_refl eq_refl Float.binop_nan f f0 (binary_nan_double f f0)) as D.
    cbn [floatPrecision floatMaxExponent] in D.
    rewrite (observation_double _ _ X), (observation_double _ _ Y), <- D, encode_double.
    reflexivity.
Qed.

Theorem float_division_formats ce m a b x y ox oy (X : observesFloat a x ox) (Y : observesFloat b y oy) :
    exists u, sem_binary_operation ce Odiv x (floatType a) y (floatType b) m = Some u /\
              observesFloat (commonFloatFormat a b) u (floatQuotientFormats a b ox oy).
Proof.
  destruct a,b.
  - exact (float_division_correct ce m _ _ _ _ _ X Y).
  - destruct x; try (destruct ox; discriminate || contradiction).
    destruct y; try (destruct oy; discriminate || contradiction).
    exact (float_division_correct ce m _ _ _ _ _ (widened_single _ _ X) Y).
  - destruct x; try (destruct ox; discriminate || contradiction).
    destruct y; try (destruct oy; discriminate || contradiction).
    exact (float_division_correct ce m _ _ _ _ _ X (widened_single _ _ Y)).
  - exact (float_division_correct ce m _ _ _ _ _ X Y).
Qed.

(* The nonzero remainder distinguishes the two sides of a subnormal tie. *)
Example division_rounding_boundaries :
  floatQuotient binary32 (bitPattern 0x3f800000) (bitPattern 0x40400000) = bitPattern 0x3eaaaaab /\
  floatQuotient binary64 (bitPattern 0x3ff0000000000000) (bitPattern 0x4008000000000000) = bitPattern 0x3fd5555555555555 /\
  floatQuotient binary32 (bitPattern 0x80000001) (bitPattern 0x40000000) = bitPattern 0x80000000 /\
  floatQuotient binary32 (bitPattern 3) (bitPattern 0x40000000) = bitPattern 2 /\
  floatQuotient binary32 (bitPattern 5) (bitPattern 0x3fffffff) = bitPattern 3 /\
  floatQuotient binary32 (bitPattern 5) (bitPattern 0x40000001) = bitPattern 2 /\
  floatQuotient binary32 (bitPattern 0x7f7fffff) (bitPattern 0x00800000) = bitPattern 0x7f800000.
Proof. repeat split; reflexivity. Qed.
