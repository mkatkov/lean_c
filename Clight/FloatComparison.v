From Stdlib Require Import ZArith SpecFloat.
From Flocq Require Import BinarySingleNaN Binary.
From compcert Require Import Integers Floats Values Ctypes Cop Clight.
From LeanCProof Require Import IntegerModel IntegerValues IntegerComparison FloatModel FloatLiteral
  FloatExpr FloatToInteger FloatFormat.
Local Open Scope Z_scope.

Local Definition orderCode c : Z := match c with Eq => 0 | Lt => -1 | Gt => 1 end.

Local Lemma orderInt_compare x y : orderInt x y = orderCode (x ?= y).
Proof.
  unfold orderInt, sameZ, lessZ. destruct (Z.compare_spec x y) as [->|L|G].
  - rewrite Z.eqb_refl. reflexivity.
  - rewrite (proj2 (Z.eqb_neq _ _) (Z.lt_neq _ _ L)), (proj2 (Z.ltb_lt _ _) L). reflexivity.
  - rewrite (proj2 (Z.eqb_neq _ _) (not_eq_sym (Z.lt_neq _ _ G))),
            (proj2 (Z.ltb_ge _ _) (Z.lt_le_incl _ _ G)). reflexivity.
Qed.

Local Lemma orderMagnitude_compare m e n f :
  orderMagnitude m e n f = orderCode (match e ?= f with Eq => m ?= n | c => c end).
Proof.
  unfold orderMagnitude, sameZ. rewrite !orderInt_compare.
  destruct (Z.compare_spec e f) as [->|L|G].
  - rewrite Z.eqb_refl. reflexivity.
  - rewrite (proj2 (Z.eqb_neq _ _) (Z.lt_neq _ _ L)). reflexivity.
  - rewrite (proj2 (Z.eqb_neq _ _) (not_eq_sym (Z.lt_neq _ _ G))). reflexivity.
Qed.

Local Lemma float_order_correct prec emax (x y : binary_float prec emax) :
    floatOrder (classifyFull (B2FF _ _ x)) (classifyFull (B2FF _ _ y)) =
    option_map orderCode (Bcompare _ _ x y).
Proof.
  destruct x as [sx|sx|sx px hx|sx mx ex hx], y as [sy|sy|sy py hy|sy my ey hy];
    destruct sx, sy; try reflexivity;
    cbn [B2FF classifyFull floatOrder classRank sameZ signMagnitude];
    rewrite orderMagnitude_compare; cbv [Bcompare BinarySingleNaN.Bcompare B2BSN BinarySingleNaN.B2SF SFcompare option_map];
    change (Z.pos mx ?= Z.pos my) with (mx ?= my)%positive;
    change (Pos.compare_cont Eq mx my) with (mx ?= my)%positive;
    destruct (ex ?= ey), (mx ?= my)%positive; reflexivity.
Qed.

Local Lemma test_correct op ord :
    cmp_of_comparison (comparisonCondition op) ord = floatTest op (option_map orderCode ord).
Proof. destruct op, ord as [[| |]|]; reflexivity. Qed.

Local Transparent Float32.cmp Float32.compare Float.cmp Float.compare.
Local Lemma compare_single op x y ox oy (X : observesFloat binary32 (Vsingle x) ox)
    (Y : observesFloat binary32 (Vsingle y) oy) :
    Val.of_bool (Float32.cmp (comparisonCondition op) x y) = intValue s32 (compareFloat op binary32 ox oy).
Proof.
  unfold compareFloat, Float32.cmp, Float32.compare. rewrite truth_repr, test_correct,
    (observation_single _ _ X), (observation_single _ _ Y), float_order_correct. reflexivity.
Qed.
Local Lemma compare_double op x y ox oy (X : observesFloat binary64 (Vfloat x) ox)
    (Y : observesFloat binary64 (Vfloat y) oy) :
    Val.of_bool (Float.cmp (comparisonCondition op) x y) = intValue s32 (compareFloat op binary64 ox oy).
Proof.
  unfold compareFloat, Float.cmp, Float.compare. rewrite truth_repr, test_correct,
    (observation_double _ _ X), (observation_double _ _ Y), float_order_correct. reflexivity.
Qed.

Theorem float_comparison_correct ce m op fmt x y ox oy
    (X : observesFloat fmt x ox) (Y : observesFloat fmt y oy) :
    sem_binary_operation ce (comparisonOperator op) x (floatType fmt) y (floatType fmt) m =
      Some (intValue s32 (compareFloat op fmt ox oy)).
Proof.
  destruct fmt, x; try (destruct ox; discriminate || contradiction);
    destruct y; try (destruct oy; discriminate || contradiction).
  - rewrite <- (compare_single op _ _ _ _ X Y). destruct op; reflexivity.
  - rewrite <- (compare_double op _ _ _ _ X Y). destruct op; reflexivity.
Qed.

Local Lemma widened_single f obs (O : observesFloat binary32 (Vsingle f) obs) :
    observesFloat binary64 (Vfloat (Float.of_single f)) (changeFormat binary32 binary64 obs).
Proof.
  destruct (float_format_cast binary32 binary64 _ _ Memory.Mem.empty O) as [v [C V]].
  change (Some (Vfloat (Float.of_single f)) = Some v) in C. injection C as <-. exact V.
Qed.

Theorem float_comparison_formats ce m op a b x y ox oy
    (X : observesFloat a x ox) (Y : observesFloat b y oy) :
    sem_binary_operation ce (comparisonOperator op) x (floatType a) y (floatType b) m =
      Some (intValue s32 (compareFormats op a b ox oy)).
Proof.
  destruct a, b.
  - exact (float_comparison_correct ce m op _ _ _ _ _ X Y).
  - destruct x; try (destruct ox; discriminate || contradiction).
    destruct y; try (destruct oy; discriminate || contradiction).
    etransitivity; [|exact (f_equal (@Some val) (compare_double op _ _ _ _ (widened_single _ _ X) Y))].
    destruct op; reflexivity.
  - destruct x; try (destruct ox; discriminate || contradiction).
    destruct y; try (destruct oy; discriminate || contradiction).
    etransitivity; [|exact (f_equal (@Some val) (compare_double op _ _ _ _ X (widened_single _ _ Y)))].
    destruct op; reflexivity.
  - exact (float_comparison_correct ce m op _ _ _ _ _ X Y).
Qed.

Theorem float_comparison_is_boolean op a b x y :
    compareFormats op a b x y = 0 \/ compareFormats op a b x y = 1.
Proof.
  unfold compareFormats, compareFormatsAt, compareFloat.
  destruct (floatTest op _); [right|left]; reflexivity.
Qed.
