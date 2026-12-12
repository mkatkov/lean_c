From Stdlib Require Import ZArith SpecFloat Lia Reals.
From Flocq Require Import Core Round Bracket BinarySingleNaN Binary Bits.
From compcert Require Import Zbits Integers Floats IEEE754_extra Values Memory Ctypes Cop Clight.
From LeanCProof Require Import I32Model IntegerModel FloatModel FloatLiteral FloatInteger FloatExpr FloatToInteger.
Local Open Scope Z_scope.

Local Lemma digits_positive p : digits2_pos p = Pos.size p.
Proof. induction p; cbn; congruence. Qed.

Lemma digits_correct m (M : 0 <= m) : Zdigits radix2 m = digitsOf m.
Proof.
  rewrite <- Zdigits2_Zdigits. destruct m as [|p|p]; [reflexivity| |lia].
  unfold digitsOf, magnitudeLog, zeroZ, zadd. rewrite Z.abs_eq by lia.
  destruct p; cbn [Zdigits2 digits2_pos Z.log2 Z.eqb]; try rewrite digits_positive, Pos2Z.inj_succ;
    reflexivity || lia.
Qed.

Lemma preferred_correct fmt m e (M : 0 <= m) :
    fexp (floatPrecision fmt) (floatMaxExponent fmt) (Zdigits radix2 m + e) = preferredExponent fmt m e.
Proof. rewrite digits_correct by exact M. destruct fmt; reflexivity. Qed.

Lemma nearest_location s q r d (P : 0 < d) (E : Z.even d = true) :
    choice_mode mode_NE s q (Bracket.new_location d r loc_Exact) = nearestQuotient q r d.
Proof.
  unfold Bracket.new_location. rewrite E. unfold Bracket.new_location_even, nearestQuotient, choice_mode,
    round_N, cond_incr, lessZ, sameZ, zadd, zmod.
  destruct (Z.eqb_spec r 0) as [->|NZ].
  - change (0 + 0) with 0. rewrite (proj2 (Z.ltb_lt 0 d) P). reflexivity.
  - replace (2 * r) with (r + r) by lia.
    destruct (Z.compare_spec (r+r) d) as [H|H|H].
    + subst d. rewrite Z.ltb_irrefl, Zeven_mod. destruct (q mod 2 =? 0); reflexivity.
    + rewrite (proj2 (Z.ltb_lt _ _) H). reflexivity.
    + rewrite (proj2 (Z.ltb_ge (r+r) d) ltac:(lia)), (proj2 (Z.ltb_lt _ _) H). reflexivity.
Qed.

(* One explicit quotient/remainder step agrees with Flocq's shift and sticky
   bit record. The unrounded quotient is also used to normalize a carry. *)
Lemma shift_stage fmt s m e (M : 0 <= m) :
  let k := dropCount fmt m e in let d := shiftScale k in
  let '(rs, e') := shr_fexp (floatPrecision fmt) (floatMaxExponent fmt) m e loc_Exact in
  shr_m rs = m / d /\ e' = e + k /\
  choice_mode mode_NE s (shr_m rs) (loc_of_shr_record rs) = roundedQuotient m d.
Proof.
  assert (P : Prec_gt_0 (floatPrecision fmt)) by (destruct fmt; reflexivity).
  rewrite shr_fexp_truncate by assumption. unfold truncate. rewrite preferred_correct by exact M.
  unfold dropCount, maxZ, zsub. set (k := preferredExponent fmt m e - e).
  destruct (Z.ltb_spec 0 k) as [K|K].
  - rewrite Z.max_r by lia. unfold truncate_aux. cbn [shr_m_shr_record_of_loc].
    rewrite shr_m_shr_record_of_loc, loc_of_shr_record_of_loc, shiftScale_power by lia.
    split; [reflexivity|]. split; [reflexivity|]. apply nearest_location.
    + change (0 < 2^k). apply Z.pow_pos_nonneg; lia.
    + change (Z.even (2^k) = true). rewrite Z.even_pow by lia. reflexivity.
  - rewrite Z.max_l by lia. change (m = m / 1 /\ e = e + 0 /\ m = roundedQuotient m 1).
    unfold roundedQuotient, nearestQuotient, zadd, floorDiv, zmod, lessZ. rewrite Z.div_1_r, Z.mod_1_r.
    split; [reflexivity|split; [lia|reflexivity]].
Qed.

Lemma scale_positive k : 0 <= k -> 0 < shiftScale k.
Proof. intro K. rewrite shiftScale_power by exact K. apply Z.pow_pos_nonneg; lia. Qed.

Lemma rounded_carry fmt s q ex (N : 0 <= q) :
  classifyFull (SF2FF (let '(r, e') := shr_fexp (floatPrecision fmt) (floatMaxExponent fmt) q ex loc_Exact in
    match shr_m r with
    | Z0 => S754_zero s | Zpos p => BinarySingleNaN.binary_fit_aux (floatPrecision fmt) (floatMaxExponent fmt) mode_NE s p e'
    | Zneg _ => S754_nan end)) = normalizeCarry fmt s q ex.
Proof.
  pose proof (shift_stage fmt s q ex N) as B.
  destruct (shr_fexp _ _ q ex loc_Exact) as [r2 ex2]. destruct B as [V2 [-> _]]. rewrite V2.
  unfold normalizeCarry, fitCarry, fitDyadic, floorDiv, zadd, zeroZ, leZ.
  set (n := q / shiftScale (dropCount fmt q ex)).
  assert (0 <= n) by (apply Z.div_pos; [exact N|apply scale_positive, Z.le_max_l]).
  destruct n as [|p|p]; [reflexivity| |lia]. unfold BinarySingleNaN.binary_fit_aux.
  replace (floatMaxExponent fmt - floatPrecision fmt) with (topExponent fmt) by (destruct fmt; reflexivity).
  destruct (ex + dropCount fmt q ex <=? topExponent fmt); reflexivity.
Qed.

Lemma aligned_correct fmt s m e (M : 0 <= m) :
  classifyFull (SF2FF (BinarySingleNaN.binary_round_aux (floatPrecision fmt) (floatMaxExponent fmt)
      mode_NE s m e loc_Exact)) = roundAligned fmt s m e.
Proof.
  unfold BinarySingleNaN.binary_round_aux, roundAligned, roundShift.
  pose proof (shift_stage fmt s m e M) as A.
  destruct (shr_fexp _ _ m e loc_Exact) as [r ex]. destruct A as [V [-> Q]]. rewrite Q.
  set (q := roundedQuotient m (shiftScale (dropCount fmt m e))) in *.
  assert (K : 0 <= dropCount fmt m e) by apply Z.le_max_l.
  assert (N : 0 <= q).
  { pose proof (le_choice_mode_le mode_NE s (shr_m r) (loc_of_shr_record r)). rewrite Q, V in H.
    pose proof (Z.div_pos m _ M (scale_positive _ K)); lia. }
  apply rounded_carry, N.
Qed.

Lemma iter_double p k : Zpos (Pos.iter xO p k) = Zpos p * 2 ^ Zpos k.
Proof.
  induction k using Pos.peano_ind; [change (Zpos p~0 = Zpos p * 2); lia|].
  rewrite Pos.iter_succ, Pos2Z.inj_succ, Z.pow_succ_r by lia.
  change (Zpos ((Pos.iter xO p k)~0)) with (Z.double (Zpos (Pos.iter xO p k))). rewrite Z.double_spec, IHk. ring.
Qed.

Lemma round_positive fmt s p e :
  classifyFull (SF2FF (BinarySingleNaN.binary_round (floatPrecision fmt) (floatMaxExponent fmt) mode_NE s p e)) =
    normalizeDyadic fmt s (Zpos p) e.
Proof.
  unfold BinarySingleNaN.binary_round, BinarySingleNaN.shl_align_fexp.
  rewrite Zpos_digits2_pos, preferred_correct by lia.
  unfold normalizeDyadic, alignDyadic, shl_align, lessZ, zeroZ.
  cbn [Z.eqb]. set (t := preferredExponent fmt (Zpos p) e).
  destruct (Z.ltb_spec t e) as [L|L]; destruct (t - e) as [|d|d] eqn:D; try lia;
    rewrite aligned_correct by lia; try reflexivity.
  unfold zmul, zsub. rewrite iter_double, shiftScale_power by lia.
  replace (e-t) with (Zpos d) by lia. reflexivity.
Qed.

(* The same normalization handles carries, tiny results and overflow. *)
Theorem normalizeDyadic_correct fmt s m e (M : 0 <= m)
    (hp : Prec_gt_0 (floatPrecision fmt)) (he : Prec_lt_emax (floatPrecision fmt) (floatMaxExponent fmt)) :
  classifyFull (B2FF _ _ (binary_normalize (floatPrecision fmt) (floatMaxExponent fmt) hp he
    mode_NE (cond_Zopp s m) e s)) = normalizeDyadic fmt s m e.
Proof.
  unfold binary_normalize. rewrite B2FF_BSN2B'. destruct m as [|p|p]; [destruct s; reflexivity| |lia].
  destruct s; cbn [cond_Zopp Z.opp BinarySingleNaN.binary_normalize]; rewrite B2SF_SF2B; apply round_positive.
Qed.

Lemma quiet32 p : Zpos (quiet_nan_32_payload p) = quietPayload binary32 (Zpos p).
Proof.
  unfold quiet_nan_32_payload, quietPayload. rewrite P_mod_two_p_eq.
  change (Zpos (Z.to_pos (Zpos (Pos.lor p 4194304) mod 8388608)) =
    Z.max 1 (Zpos (Pos.lor p 4194304) mod 8388608)).
  destruct (Zpos (Pos.lor p 4194304) mod 8388608); cbn [Z.to_pos]; lia.
Qed.
Lemma quiet64 p : Zpos (quiet_nan_64_payload p) = quietPayload binary64 (Zpos p).
Proof.
  unfold quiet_nan_64_payload, quietPayload. rewrite P_mod_two_p_eq.
  change (Zpos (Z.to_pos (Zpos (Pos.lor p 2251799813685248) mod 4503599627370496)) =
    Z.max 1 (Zpos (Pos.lor p 2251799813685248) mod 4503599627370496)).
  destruct (Zpos (Pos.lor p 2251799813685248) mod 4503599627370496); cbn [Z.to_pos]; lia.
Qed.

Local Lemma payload_left p n : Zpos (Pos.shiftl_nat p n) = Zpos p * 2 ^ Z.of_nat n.
Proof.
  induction n; [change (Zpos p = Zpos p * 1); ring|].
  rewrite Nat2Z.inj_succ, Z.pow_succ_r by lia.
  change (Zpos (Pos.shiftl_nat p (S n))) with (Z.double (Zpos (Pos.shiftl_nat p n))).
  rewrite Z.double_spec, IHn. ring.
Qed.
Local Lemma payload_right p n : Zpos (Pos.shiftr_nat p n) = Z.max 1 (Zpos p / 2 ^ Z.of_nat n).
Proof.
  assert (one : forall q, Zpos (Pos.div2 q) = Z.max 1 (Zpos q / 2)).
  { intro q. rewrite <- Z.div2_div. destruct q; cbn [Pos.div2 Z.div2]; lia. }
  induction n; [change (Zpos p = Z.max 1 (Zpos p / 1)); rewrite Z.div_1_r; lia|].
  change (Zpos (Pos.shiftr_nat p (S n))) with (Zpos (Pos.div2 (Pos.shiftr_nat p n))).
  rewrite one, IHn, Nat2Z.inj_succ, Z.pow_succ_r by lia.
  rewrite Z.mul_comm, <- Z.div_div by (pose proof (Z.pow_pos_nonneg 2 (Z.of_nat n) ltac:(lia) ltac:(lia)); lia).
  set (q := Zpos p / 2^Z.of_nat n).
  destruct (Z.max_spec 1 q) as [[H ->]|[H ->]]; [reflexivity|].
  rewrite (Z.max_l 1 (q/2)) by (apply Z.div_le_upper_bound; lia). reflexivity.
Qed.

Local Lemma nan_widen p : Zpos (quiet_nan_64_payload (Float.expand_nan_payload p)) = widenPayload (Zpos p).
Proof. unfold widenPayload, Float.expand_nan_payload. rewrite quiet64, payload_left. reflexivity. Qed.
Local Lemma nan_narrow p : Zpos (quiet_nan_32_payload (Float.reduce_nan_payload p)) = narrowPayload (Zpos p).
Proof. unfold narrowPayload, Float.reduce_nan_payload. rewrite quiet32, payload_right, quiet64. reflexivity. Qed.

Local Transparent Float.of_single Float.to_single.
Local Opaque quiet_nan_32_payload quiet_nan_64_payload Float.expand_nan_payload Float.reduce_nan_payload
  widenPayload narrowPayload.
Theorem class_widen f : classifyFull (B2FF 53 1024 (Float.of_single f)) =
    convertClass binary64 (classifyFull (B2FF 24 128 f)).
Proof.
  destruct f as [s|s|s p P|s p e H]; [reflexivity|reflexivity| |].
  - cbn [Float.of_single Bconv]. rewrite build_nan_correct.
    change (ieeeNaN s (Zpos (quiet_nan_64_payload (Float.expand_nan_payload p))) = ieeeNaN s (widenPayload (Zpos p))).
    now rewrite nan_widen.
  - exact (normalizeDyadic_correct binary64 s (Zpos p) e ltac:(lia) eq_refl eq_refl).
Qed.
Theorem class_narrow f : classifyFull (B2FF 24 128 (Float.to_single f)) =
    convertClass binary32 (classifyFull (B2FF 53 1024 f)).
Proof.
  destruct f as [s|s|s p P|s p e H]; [reflexivity|reflexivity| |].
  - cbn [Float.to_single Bconv]. rewrite build_nan_correct.
    change (ieeeNaN s (Zpos (quiet_nan_32_payload (Float.reduce_nan_payload p))) = ieeeNaN s (narrowPayload (Zpos p))).
    now rewrite nan_narrow.
  - exact (normalizeDyadic_correct binary32 s (Zpos p) e ltac:(lia) eq_refl eq_refl).
Qed.

(* Packing a canonical class gives the exact stored word, including NaN
   payloads, signed zero and subnormal significands. *)
Local Lemma encode_fields fmt mw ew (M : 2^mw = fractionSpan fmt) (E : 2^ew = exponentSpan fmt)
    (L : emin (mw+1) (2^(ew-1)) = leastExponent fmt) (W : 0 <= mw)
    (f : binary_float (mw+1) (2^(ew-1))) :
  encodeClass fmt (classifyFull (B2FF _ _ f)) = bits_of_binary_float mw ew f.
Proof.
  destruct f as [s|s|s p H|s p e H]; cbn [B2FF classifyFull encodeClass bits_of_binary_float];
    unfold fieldBits, join_bits, zadd, zmul, zsub; rewrite Z.shiftl_mul_pow2 by exact W;
    try rewrite M; try rewrite E; try reflexivity.
  rewrite L, Z.shiftl_mul_pow2, M by exact W. unfold lessZ. destruct (Z.ltb_spec (Zpos p) (fractionSpan fmt)) as [A|A];
    destruct (Z.leb_spec 0 (Zpos p - fractionSpan fmt)); try lia; reflexivity.
Qed.

Local Transparent Float.to_bits Float32.to_bits.
Lemma encode_single f : encodeClass binary32 (classifyFull (B2FF 24 128 f)) = Int.unsigned (Float32.to_bits f).
Proof.
  rewrite (encode_fields binary32 23 8 eq_refl eq_refl eq_refl ltac:(lia)).
  unfold Float32.to_bits, bits_of_b32. rewrite Int.unsigned_repr; [reflexivity|].
  pose proof (bits_of_binary_float_range 23 8 ltac:(lia) ltac:(lia) f).
  change (2^(23+8+1)) with 4294967296 in H. change Int.max_unsigned with 4294967295. lia.
Qed.
Lemma encode_double f : encodeClass binary64 (classifyFull (B2FF 53 1024 f)) = Int64.unsigned (Float.to_bits f).
Proof.
  rewrite (encode_fields binary64 52 11 eq_refl eq_refl eq_refl ltac:(lia)).
  unfold Float.to_bits, bits_of_b64. rewrite Int64.unsigned_repr; [reflexivity|].
  pose proof (bits_of_binary_float_range 52 11 ltac:(lia) ltac:(lia) f).
  change (2^(52+11+1)) with 18446744073709551616 in H. change Int64.max_unsigned with 18446744073709551615. lia.
Qed.

Local Lemma nonzero_strict p e f : B2R p e f <> 0%R -> is_finite_strict p e f = true.
Proof. destruct f; cbn [B2R is_finite_strict]; congruence. Qed.

Local Lemma class_integer fmt (hp : Prec_gt_0 (floatPrecision fmt))
    (he : Prec_lt_emax (floatPrecision fmt) (floatMaxExponent fmt)) f z s
    (N : B2R (floatPrecision fmt) (floatMaxExponent fmt) f = IZR z)
    (F : is_finite _ _ f = true) (S : Bsign _ _ f = s) :
  classifyFull (B2FF _ _ f) = observationClass fmt (roundedValue z s).
Proof.
  cbn [observationClass]. unfold zeroZ. destruct (Z.eqb_spec z 0) as [->|NZ].
  - assert (f = B754_zero _ _ s) by (apply B2R_Bsign_inj; try assumption; reflexivity). subst f. reflexivity.
  - pose proof (BofZ_correct _ _ hp he z) as C.
    assert (G : round radix2 (fexp (floatPrecision fmt) (floatMaxExponent fmt)) (round_mode mode_NE) (IZR z) = IZR z).
    { apply round_generic; [apply valid_rnd_round_mode|]. rewrite <- N. apply generic_format_B2R. }
    rewrite G in C.
    rewrite Rlt_bool_true in C by (rewrite <- N; apply abs_B2R_lt_emax).
    destruct C as [V [Finite Sign]]. rewrite <- (normalizeDyadic_correct fmt _ _ 0 (Z.abs_nonneg z) hp he).
    assert (X : BofZ _ _ hp he z = f).
    { apply B2R_inj; try (apply nonzero_strict; rewrite V || rewrite N; apply eq_IZR_contrapositive; exact NZ). congruence. }
    rewrite <- X. unfold BofZ, lessZ, absZ. destruct z; [contradiction|reflexivity|].
    unfold binary_normalize. rewrite !B2FF_BSN2B'. reflexivity.
Qed.

Lemma observation_single f obs (V : observesFloat binary32 (Vsingle f) obs) :
    observationClass binary32 obs = classifyFull (B2FF 24 128 f).
Proof.
  destruct obs as [bits|z s].
  - cbn [observesFloat observeFloat] in V. injection V as <-. symmetry. apply classify_single.
  - destruct V as [N [F S]]. symmetry. apply (class_integer binary32 eq_refl eq_refl _ _ _ N F S).
Qed.
Lemma observation_double f obs (V : observesFloat binary64 (Vfloat f) obs) :
    observationClass binary64 obs = classifyFull (B2FF 53 1024 f).
Proof.
  destruct obs as [bits|z s].
  - cbn [observesFloat observeFloat] in V. injection V as <-. symmetry. apply classify_double.
  - destruct V as [N [F S]]. symmetry. apply (class_integer binary64 eq_refl eq_refl _ _ _ N F S).
Qed.

Theorem float_format_cast src dst v obs m (V : observesFloat src v obs) :
    exists u, sem_cast v (floatType src) (floatType dst) m = Some u /\
              observesFloat dst u (changeFormat src dst obs).
Proof.
  destruct src, dst, v; try (destruct obs; discriminate || contradiction).
  - eexists; split; [reflexivity|exact V].
  - eexists; split; [reflexivity|]. cbn [changeFormat crossFormat observesFloat observeFloat].
    rewrite (observation_single _ _ V), <- class_widen, encode_double. reflexivity.
  - eexists; split; [reflexivity|]. cbn [changeFormat crossFormat observesFloat observeFloat].
    rewrite (observation_double _ _ V), <- class_narrow, encode_single. reflexivity.
  - eexists; split; [reflexivity|exact V].
Qed.

Theorem widen_finite_exact f (F : is_finite 24 128 f = true) :
  B2R 53 1024 (Float.of_single f) = B2R 24 128 f /\
  is_finite 53 1024 (Float.of_single f) = true /\ Bsign 53 1024 (Float.of_single f) = Bsign 24 128 f.
Proof. exact (Bconv_widen_exact 24 128 53 1024 eq_refl eq_refl eq_refl ltac:(lia) ltac:(lia) Float.of_single_nan mode_NE f F). Qed.

Theorem narrow_finite_rounding f (F : is_finite 53 1024 f = true) :
  let rounded := round radix2 (fexp 24 128) (round_mode mode_NE) (B2R 53 1024 f) in
  if Rlt_bool (Rabs rounded) (bpow radix2 128) then
    B2R 24 128 (Float.to_single f) = rounded /\ is_finite 24 128 (Float.to_single f) = true /\
    Bsign 24 128 (Float.to_single f) = Bsign 53 1024 f
  else B2FF 24 128 (Float.to_single f) = F754_infinity (Bsign 53 1024 f).
Proof. exact (Bconv_correct 53 1024 24 128 eq_refl eq_refl Float.to_single_nan mode_NE f F). Qed.

(* Ties exercise both parity outcomes, the subnormal/normal transition and
   overflow. The general cast and word proofs above quantify over all inputs. *)
Example narrowing_boundaries :
  changeFormat binary64 binary32 (bitPattern 0x3ff0000010000000) = bitPattern 0x3f800000 /\
  changeFormat binary64 binary32 (bitPattern 0x3ff0000030000000) = bitPattern 0x3f800002 /\
  changeFormat binary64 binary32 (bitPattern 0xb690000000000000) = bitPattern 0x80000000 /\
  changeFormat binary64 binary32 (bitPattern 0x380fffffe0000000) = bitPattern 0x00800000 /\
  changeFormat binary64 binary32 (bitPattern 0x47effffff0000000) = bitPattern 0x7f800000.
Proof. repeat split; reflexivity. Qed.

Lemma widened_single f obs (O : observesFloat binary32 (Vsingle f) obs) :
    observesFloat binary64 (Vfloat (Float.of_single f)) (changeFormat binary32 binary64 obs).
Proof.
  destruct (float_format_cast binary32 binary64 _ _ Memory.Mem.empty O) as [v [C V]].
  change (Some (Vfloat (Float.of_single f)) = Some v) in C. injection C as <-. exact V.
Qed.
