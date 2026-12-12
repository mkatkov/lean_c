From Stdlib Require Import ZArith Bool.
From Flocq Require Import Binary.
From compcert Require Import Integers Floats Values Memory Ctypes Cop Clight.
From LeanCProof Require Import IntegerModel IntegerValues IntegerComparison FloatModel FloatLiteral
  FloatExpr FloatToInteger FloatFormat.

Definition floatUnaryOperator op := match op with floatNeg => Oneg | floatNot => Onotbool end.

Local Transparent Float.neg Float32.neg Float.cmp Float32.cmp Float.compare Float32.compare Float.zero Float32.zero.

Local Lemma single_neg f : classifyFull (B2FF 24 128 (Float32.neg f)) =
    negClass (classifyFull (B2FF 24 128 f)).
Proof. destruct f; reflexivity. Qed.
Local Lemma double_neg f : classifyFull (B2FF 53 1024 (Float.neg f)) =
    negClass (classifyFull (B2FF 53 1024 f)).
Proof. destruct f; reflexivity. Qed.

Local Lemma single_zero f : Float32.cmp Ceq f Float32.zero = classIsZero (classifyFull (B2FF 24 128 f)).
Proof. destruct f; destruct s; reflexivity. Qed.
Local Lemma double_zero f : Float.cmp Ceq f Float.zero = classIsZero (classifyFull (B2FF 53 1024 f)).
Proof. destruct f; destruct s; reflexivity. Qed.

Theorem float_bool_value fmt v obs m (V : observesFloat fmt v obs) :
    bool_val v (floatType fmt) m = Some (negb (classIsZero (observationClass fmt obs))).
Proof.
  destruct fmt, v; try (destruct obs; discriminate || contradiction).
  - rewrite (observation_single _ _ V), <- single_zero. reflexivity.
  - rewrite (observation_double _ _ V), <- double_zero. reflexivity.
Qed.

Theorem float_neg_correct fmt v obs m (V : observesFloat fmt v obs) :
    exists u, sem_unary_operation Oneg v (floatType fmt) m = Some u /\ observesFloat fmt u (negFloat fmt obs).
Proof.
  destruct fmt, v; try (destruct obs; discriminate || contradiction); eexists; split; try reflexivity.
  - cbn [negFloat observesFloat observeFloat]. rewrite (observation_single _ _ V), <- single_neg, encode_single. reflexivity.
  - cbn [negFloat observesFloat observeFloat]. rewrite (observation_double _ _ V), <- double_neg, encode_double. reflexivity.
Qed.

Theorem float_not_correct fmt v obs m (V : observesFloat fmt v obs) :
    sem_unary_operation Onotbool v (floatType fmt) m = Some (intValue s32 (notFloat fmt obs)).
Proof.
  unfold sem_unary_operation, sem_notbool. rewrite (float_bool_value _ _ _ m V).
  cbn [Coqlib.option_map]. rewrite negb_involutive, truth_repr. reflexivity.
Qed.
