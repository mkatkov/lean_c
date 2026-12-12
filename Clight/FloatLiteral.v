From Stdlib Require Import ZArith Lia.
From compcert Require Import Integers Floats Values Memory Ctypes Clight Clightdefs.
From LeanCProof Require Import I32Model IntegerModel IntegerValues FloatModel Execution.
Local Open Scope Z_scope.

Definition floatType fmt := match fmt with binary32 => tfloat | binary64 => tdouble end.
Definition floatValue fmt z :=
  match fmt with
  | binary32 => Vsingle (Float32.of_bits (Int.repr z))
  | binary64 => Vfloat (Float.of_bits (Int64.repr z))
  end.
Definition floatConstant fmt z :=
  match fmt with
  | binary32 => Econst_single (Float32.of_bits (Int.repr z)) tfloat
  | binary64 => Econst_float (Float.of_bits (Int64.repr z)) tdouble
  end.

(* Bit observation is reflexive even on NaNs and distinguishes both zeros. *)
Definition observeFloat fmt (v : val) : option Z :=
  match fmt, v with
  | binary32, Vsingle s => Some (Int.unsigned (Float32.to_bits s))
  | binary64, Vfloat d => Some (Int64.unsigned (Float.to_bits d))
  | _, _ => None end.

Lemma float_observe_repr fmt z (R : inRange (floatBitsKind fmt) z) :
    observeFloat fmt (floatValue fmt z) = Some z.
Proof.
  destruct fmt; cbn [floatValue observeFloat];
    [rewrite Float32.to_of_bits, Int.unsigned_repr |rewrite Float.to_of_bits, Int64.unsigned_repr];
    try reflexivity; unfold inRange in R; cbn [floatBitsKind lowerBound span] in R.
  - change (0 <= z <= 4294967295). lia.
  - change (0 <= z <= 18446744073709551615). lia.
Qed.

Lemma float_repr_observe fmt v z (H : observeFloat fmt v = Some z) : v = floatValue fmt z.
Proof.
  destruct fmt, v; cbn [observeFloat floatValue] in *; try discriminate;
    injection H as <-; [rewrite Int.repr_unsigned, Float32.of_to_bits
                       |rewrite Int64.repr_unsigned, Float.of_to_bits]; reflexivity.
Qed.

Lemma floatLiteralBits_range fmt w z (D : floatLiteralBits fmt w = Some z) :
    inRange (floatBitsKind fmt) z.
Proof.
  unfold floatLiteralBits in D. destruct (decodeInt w) as [t|]; [|discriminate].
  destruct t as [k p| | | | | | | |]; try discriminate.
  destruct fmt, k; cbn [bind1 readFloatBits floatBitsKind kindNumber sameN] in D;
    try discriminate; apply checkInt_some in D as [-> R]; exact R.
Qed.

Definition FloatLiteralCorrect fmt z ast :=
  typeof ast = floatType fmt /\ forall ge e le m,
    eval_expr ge e le m ast (floatValue fmt z) /\
    forall v, eval_expr ge e le m ast v <-> observeFloat fmt v = Some z.

Theorem floatLiteral_correct fmt z (R : inRange (floatBitsKind fmt) z) :
    FloatLiteralCorrect fmt z (floatConstant fmt z).
Proof.
  split; [destruct fmt; reflexivity|]. intros ge e le m.
  assert (E : eval_expr ge e le m (floatConstant fmt z) (floatValue fmt z))
    by (destruct fmt; constructor).
  split; [exact E|]. intro v. split.
  - intro V. rewrite (proj1 (evaluation_unique ge e le m) _ _ V _ E). apply float_observe_repr, R.
  - intro H. rewrite (float_repr_observe _ _ _ H). exact E.
Qed.

Definition checkedFloatLiteral fmt w z (D : floatLiteralBits fmt w = Some z) :
    { ast : expr | FloatLiteralCorrect fmt z ast } :=
  exist _ (floatConstant fmt z) (floatLiteral_correct fmt z (floatLiteralBits_range fmt w z D)).

(* The caller supplies only the format and word. A successful decoding
   packages the decoded bits and actual AST with their evaluation theorem. *)
Local Definition certifyDecodedFloat fmt w d (D : floatLiteralBits fmt w = d) :
    option { p : Z * expr | floatLiteralBits fmt w = Some (fst p) /\ FloatLiteralCorrect fmt (fst p) (snd p) } :=
  match d as result return floatLiteralBits fmt w = result -> _ with
  | Some z => fun H => Some (exist _ (z, floatConstant fmt z)
      (conj H (floatLiteral_correct fmt z (floatLiteralBits_range fmt w z H))))
  | None => fun _ => None
  end D.

Definition certifyFloatLiteral fmt w := certifyDecodedFloat fmt w (floatLiteralBits fmt w) eq_refl.

Theorem certifyFloatLiteral_exact fmt w :
    option_map (@proj1_sig _ _) (certifyFloatLiteral fmt w) =
      option_map (fun z => (z, floatConstant fmt z)) (floatLiteralBits fmt w).
Proof.
  assert (project : forall d (D : floatLiteralBits fmt w = d),
    option_map (@proj1_sig _ _) (certifyDecodedFloat fmt w d D) =
      option_map (fun z => (z, floatConstant fmt z)) d).
  { intros [z|] D; reflexivity. } apply project.
Qed.
