From Stdlib Require Import ZArith.
From Flocq Require Import Binary.
From compcert Require Import Values Ctypes Clight.
From LeanCProof Require Import I32Model IntegerModel IntegerConversions Execution FloatModel FloatLiteral FloatInteger.
Local Open Scope Z_scope.

Definition lowerFloat t :=
  match t with
  | floatBitsNode fmt z => floatConstant fmt z
  | floatIntNode fmt a => Ecast (lowerInteger a) (floatType fmt)
  end.

Definition observesFloat fmt v observation :=
  match observation with
  | bitPattern bits => observeFloat fmt v = Some bits
  | roundedValue z sign => finiteIntegerValue fmt v z sign
  end.

(* Either observation specifies a single target value, even at signed zero. *)
Theorem observesFloat_unique fmt a b obs :
    observesFloat fmt a obs -> observesFloat fmt b obs -> a = b.
Proof.
  destruct obs as [bits|z sign].
  - intros A B. rewrite (float_repr_observe _ _ bits A), (float_repr_observe _ _ bits B). reflexivity.
  - destruct fmt, a, b; cbn [observesFloat finiteIntegerValue]; try contradiction;
      intros [A [F S]] [B [G T]]; f_equal; apply B2R_Bsign_inj; congruence.
Qed.

Theorem lowerFloat_type t : typeof (lowerFloat t) = floatType (floatKind t).
Proof. destruct t as [[|] z|fmt a]; reflexivity. Qed.

Theorem lowerFloat_correct t lookup le (M : integerMatches lookup le) ge e m obs
    (D : floatMeaning lookup t = Some obs) :
    (exists v, eval_expr ge e le m (lowerFloat t) v) /\
    forall v, eval_expr ge e le m (lowerFloat t) v <-> observesFloat (floatKind t) v obs.
Proof.
  destruct t as [fmt z|fmt a].
  - cbn [floatMeaning] in D. destruct (checkInt (floatBitsKind fmt) z) as [u|] eqn:K; [|discriminate].
    apply checkInt_some in K as [-> R]. injection D as <-.
    destruct (proj2 (floatLiteral_correct _ _ R) ge e le m) as [E V]. split; [eauto|exact V].
  - cbn [floatMeaning] in D. destruct (intMeaning lookup a) as [z|] eqn:K; [|discriminate].
    injection D as <-. destruct (lowerInteger_correct _ _ _ M ge e m z K) as [R E].
    destruct (integer_float_expression fmt ge e le m _ _ _ (lowerInteger_type a) R E) as [N V].
    split; [exists (floatFromInteger fmt z); apply V; reflexivity|].
    intro v. rewrite V. split; [intros ->; exact N|].
    intro H. exact (observesFloat_unique fmt v _ (integerObservation fmt z) H N).
Qed.

Definition FloatWordCorrect w fmt ast :=
  typeof ast = floatType fmt /\ forall lookup le, integerMatches lookup le -> forall ge e m obs,
    floatWordValue lookup w = Some obs ->
    (exists v, eval_expr ge e le m ast v) /\
    forall v, eval_expr ge e le m ast v <-> observesFloat fmt v obs.

Theorem floatWord_correct w t (D : decodeFloat w = Some t) : FloatWordCorrect w (floatKind t) (lowerFloat t).
Proof.
  split; [apply lowerFloat_type|]. intros lookup le M ge e m obs V.
  unfold floatWordValue in V. rewrite D in V. apply (lowerFloat_correct _ _ _ M _ _ _ _ V).
Qed.

Local Definition certifyDecodedFloatExpr w d (D : decodeFloat w = d) :
    option { p : BinaryFloatFormat * expr | FloatWordCorrect w (fst p) (snd p) } :=
  match d as result return decodeFloat w = result -> _ with
  | Some t => fun H => Some (exist _ (floatKind t, lowerFloat t) (floatWord_correct w t H))
  | None => fun _ => None end D.
Definition certifyFloatWord w := certifyDecodedFloatExpr w (decodeFloat w) eq_refl.

Theorem certifyFloatWord_exact w :
    option_map (@proj1_sig _ _) (certifyFloatWord w) =
    option_map (fun t => (floatKind t, lowerFloat t)) (decodeFloat w).
Proof.
  assert (project : forall d (D : decodeFloat w = d),
    option_map (@proj1_sig _ _) (certifyDecodedFloatExpr w d D) =
    option_map (fun t => (floatKind t, lowerFloat t)) d).
  { intros [t|] D; reflexivity. } apply project.
Qed.

Definition checkedFloat {A} (P : A -> temp_env -> Prop) (value : A -> FloatObservation)
    w t (syntax : decodeFloat w = Some t) (bindings : A -> N -> option (IntKind * Z))
    (initialized : forall x le, P x le -> integerMatches (bindings x) le)
    (defined : forall x le, P x le -> floatWordValue (bindings x) w = Some (value x)) :
    { ast : expr | typeof ast = floatType (floatKind t) /\ forall x le, P x le -> forall ge e m,
      exists! v, eval_expr ge e le m ast v /\ observesFloat (floatKind t) v (value x) }.
Proof.
  destruct (floatWord_correct w t syntax) as [T C]. exists (lowerFloat t).
  split; [exact T|]. intros x le H ge e m.
  destruct (C (bindings x) le (initialized x le H) ge e m _ (defined x le H)) as [[v E] V].
  exists v. split; [split; [exact E|apply V, E]|].
  intros u [U _]. exact (proj1 (evaluation_unique ge e le m) _ _ E _ U).
Defined.
