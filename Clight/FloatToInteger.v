From Stdlib Require Import Reals SpecFloat ZArith Bool Lia.
From Flocq Require Import Core Binary Bits.
From compcert Require Import Integers Floats IEEE754_extra Values Memory Ctypes Cop Clight Clightdefs.
From LeanCProof Require Import I32Model IntegerModel IntegerValues Execution FloatModel FloatLiteral FloatInteger FloatExpr.
Local Open Scope Z_scope.

Definition classifyFull f :=
  match f with
  | F754_zero s => ieeeZero s | F754_infinity s => ieeeInfinity s
  | F754_nan s p => ieeeNaN s (Zpos p)
  | F754_finite s m e => ieeeFinite s (Zpos m) e end.

Local Definition exponentBits fmt : Z := match fmt with binary32 => 8 | binary64 => 11 end.
Local Definition fractionBits fmt : Z := match fmt with binary32 => 23 | binary64 => 52 end.

Lemma decodeBits_correct fmt z :
    classifyFull (binary_float_of_bits_aux (fractionBits fmt) (exponentBits fmt) z) = decodeBits fmt z.
Proof.
  assert (F : 2 ^ fractionBits fmt = fractionSpan fmt) by (destruct fmt; reflexivity).
  assert (E : 2 ^ exponentBits fmt = exponentSpan fmt) by (destruct fmt; reflexivity).
  assert (L : emin (fractionBits fmt + 1) (2 ^ (exponentBits fmt - 1)) = leastExponent fmt)
    by (destruct fmt; reflexivity).
  unfold binary_float_of_bits_aux, split_bits, decodeBits, decodeFields.
  unfold leZ, zmul, zmod, floorDiv, zeroZ, sameZ, zsub, zadd. rewrite F, E, L.
  set (m := z mod fractionSpan fmt).
  set (e := (z / fractionSpan fmt) mod exponentSpan fmt).
  assert (P : 0 < fractionSpan fmt) by (destruct fmt; reflexivity).
  pose proof (Z.mod_pos_bound z (fractionSpan fmt) P) as M. fold m in M.
  destruct (e =? 0); [destruct m; try reflexivity; lia|].
  destruct (e =? exponentSpan fmt - 1); [destruct m; try reflexivity; lia|].
  destruct (m + fractionSpan fmt) eqn:N; try reflexivity; lia.
Qed.

Local Transparent Float.of_bits Float32.of_bits.

Theorem classify_single f : classifyFull (B2FF 24 128 f) = decodeBits binary32 (Int.unsigned (Float32.to_bits f)).
Proof.
  rewrite <- (Float32.of_to_bits f) at 1. unfold Float32.of_bits, b32_of_bits, binary_float_of_bits.
  rewrite B2FF_FF2B. apply (decodeBits_correct binary32).
Qed.
Theorem classify_double f : classifyFull (B2FF 53 1024 f) = decodeBits binary64 (Int64.unsigned (Float.to_bits f)).
Proof.
  rewrite <- (Float.of_to_bits f) at 1. unfold Float.of_bits, b64_of_bits, binary_float_of_bits.
  rewrite B2FF_FF2B. apply (decodeBits_correct binary64).
Qed.

Local Lemma truncate_fields p e (f : binary_float p e) :
    truncateClass (classifyFull (B2FF p e f)) = ZofB p e f.
Proof.
  destruct f as [s|s|s pay H|s m ex H]; try reflexivity.
  destruct ex as [|n|n]; cbn [truncateClass classifyFull B2FF ZofB truncatedMagnitude lessZ];
    unfold truncatedMagnitude, lessZ; cbn [Z.ltb Z.compare]; unfold zmul, floorDiv, zneg;
    rewrite shiftScale_power by lia; destruct s; cbn [signMagnitude cond_Zopp zneg];
    unfold zneg; try rewrite Z.mul_opp_l; try change (2 ^ 0) with 1; try rewrite Z.mul_1_r; reflexivity.
Qed.

Definition truncTarget fmt v :=
  match fmt, v with
  | binary32, Vsingle f => ZofB 24 128 f
  | binary64, Vfloat f => ZofB 53 1024 f
  | _, _ => None end.

Theorem truncateFloat_correct fmt v obs (O : observesFloat fmt v obs) :
    truncTarget fmt v = truncateFloat fmt obs.
Proof.
  destruct obs as [bits|z s].
  - destruct fmt, v; cbn [observesFloat observeFloat] in O; try discriminate; injection O as <-;
      cbn [truncateFloat truncTarget]; [rewrite <- classify_single|rewrite <- classify_double];
      symmetry; apply truncate_fields.
  - destruct fmt, v; cbn [observesFloat finiteIntegerValue] in O; try contradiction;
      destruct O as [N [F S]]; cbn [truncateFloat truncTarget];
      rewrite ZofB_correct, F, N, Ztrunc_IZR; reflexivity.
Qed.

Local Definition registerFits k z :=
  (lowerBound (castRegister k) <=? z) && (z <=? lowerBound (castRegister k) + span (castRegister k) - 1).
Local Lemma registerFits_range k z : registerFits k z = true <-> inRange (castRegister k) z.
Proof. unfold registerFits, inRange. rewrite Bool.andb_true_iff, !Z.leb_le. lia. Qed.
Local Lemma checked_register k z :
    checkInt (castRegister k) z = if registerFits k z then Some z else None.
Proof.
  destruct (registerFits k z) eqn:F; [apply checkInt_some; split; [reflexivity|apply registerFits_range, F]|].
  destruct (checkInt (castRegister k) z) eqn:C; [|reflexivity].
  apply checkInt_some in C as [_ R]. apply registerFits_range in R. congruence.
Qed.

Local Definition narrowedRegister k z :=
  match k with
  | s8 => Vint (cast_int_int I8 Signed (Int.repr z)) | u8 => Vint (cast_int_int I8 Unsigned (Int.repr z))
  | s16 => Vint (cast_int_int I16 Signed (Int.repr z)) | u16 => Vint (cast_int_int I16 Unsigned (Int.repr z))
  | _ => intValue k z end.
Local Lemma narrowedRegister_value k z (m : mem) (R : inRange (castRegister k) z) :
    narrowedRegister k z = intValue k (convertInt k z).
Proof.
  pose proof (int_cast_value (castRegister k) k z m R) as C.
  assert (S : sem_cast (intValue (castRegister k) z) (intType (castRegister k)) (intType k) m =
      Some (narrowedRegister k z)) by (destruct k; reflexivity).
  rewrite S in C. now injection C.
Qed.

Local Transparent Float.to_int Float.to_intu Float.to_long Float.to_longu
                  Float32.to_int Float32.to_intu Float32.to_long Float32.to_longu.

Local Lemma register_float_cast fmt k v m :
  sem_cast v (floatType fmt) (intType k) m =
    match truncTarget fmt v with
    | Some z => if registerFits k z then Some (narrowedRegister k z) else None
    | None => None end.
Proof.
  destruct fmt, k, v; try reflexivity;
    cbv [sem_cast classify_cast floatType intType tfloat tdouble tschar tuchar tshort tushort tint tuint tlong tulong
      intsize_eq intsize_rec intsize_rect cast_float_int cast_single_int cast_float_long cast_single_long
      Float.to_int Float.to_intu Float.to_long Float.to_longu
      Float32.to_int Float32.to_intu Float32.to_long Float32.to_longu ZofB_range truncTarget];
    match goal with |- _ = match ?v with _ => _ end => destruct v as [n|]; [|reflexivity] end;
    match goal with |- _ = (if ?ok then _ else _) => destruct ok eqn:K;
      match goal with |- context [if ?test then _ else _] => change test with ok end;
      rewrite K; reflexivity end.
Qed.

Theorem float_integer_operation fmt k v m obs (V : observesFloat fmt v obs) :
  sem_cast v (floatType fmt) (intType k) m = option_map (intValue k) (floatToInt fmt k obs).
Proof.
  rewrite register_float_cast, (truncateFloat_correct _ _ _ V).
  unfold floatToInt. destruct (truncateFloat fmt obs) as [z|]; [|reflexivity].
  cbn [bind1]. unfold narrowTruncated. rewrite checked_register.
  destruct (registerFits k z) eqn:R; [|reflexivity].
  cbn [bind1 option_map]. f_equal. apply (narrowedRegister_value k z m), registerFits_range, R.
Qed.

Theorem float_integer_expression_exact fmt k ge e le m ast v obs out
    (T : typeof ast = floatType fmt) (E : eval_expr ge e le m ast v) (V : observesFloat fmt v obs) :
    eval_expr ge e le m (Ecast ast (intType k)) out <->
    option_map (intValue k) (floatToInt fmt k obs) = Some out.
Proof.
  rewrite <- (float_integer_operation _ _ _ m _ V), <- T. split.
  - intro H. inversion H; subst.
    + rewrite (proj1 (evaluation_unique ge e le m) _ _ E _ H2). exact H4.
    + match goal with L : eval_lvalue _ _ _ _ (Ecast _ _) _ _ _ |- _ => inversion L end.
  - intro S. eapply eval_Ecast; eassumption.
Qed.

Theorem floatToInt_some fmt k obs n : floatToInt fmt k obs = Some n <->
  exists z, truncateFloat fmt obs = Some z /\ inRange (castRegister k) z /\ convertInt k z = n.
Proof.
  unfold floatToInt. destruct (truncateFloat fmt obs) as [z|] eqn:T; cbn [bind1].
  - unfold narrowTruncated. rewrite checked_register. destruct (registerFits k z) eqn:C.
    + apply registerFits_range in C. cbn [bind1]. split.
      * intro E. injection E as <-. eauto.
      * intros [u [H [_ V]]]. injection H as <-. now subst.
    + split; [discriminate|]. intros [u [H [R _]]]. injection H as <-.
      apply registerFits_range in R. congruence.
  - split; [discriminate|]. intros [u [H _]]. discriminate.
Qed.
