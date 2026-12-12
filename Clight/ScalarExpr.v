From Stdlib Require Import ZArith.
From compcert Require Import Values Memory Ctypes Cop Clight.
From LeanCProof Require Import I32Model IntegerModel IntegerConversions Execution FloatModel
  FloatLiteral FloatInteger FloatExpr FloatToInteger.
Local Open Scope Z_scope.

Definition scalarType k := match k with scalarInt i => intType i | scalarFloat f => floatType f end.
Fixpoint lowerScalar t : expr :=
  match t with
  | integerLeaf a => lowerInteger a | floatingLeaf a => lowerFloat a
  | scalarCast dst a => Ecast (lowerScalar a) (scalarType dst) end.

Lemma lowerScalar_type t : typeof (lowerScalar t) = scalarType (scalarKind t).
Proof. destruct t; [apply lowerInteger_type|apply lowerFloat_type|reflexivity]. Qed.

Definition representsScalar k v obs :=
  match k, obs with
  | scalarInt i, integerResult z => inRange i z /\ v = intValue i z
  | scalarFloat f, floatResult val => observesFloat f v val
  | _, _ => False end.

Lemma representsScalar_unique k x y obs : representsScalar k x obs -> representsScalar k y obs -> x = y.
Proof.
  destruct k, obs; cbn [representsScalar]; try contradiction; [intuition congruence|apply observesFloat_unique].
Qed.

Lemma castObservation_correct src dst obs out v m (R : representsScalar src v obs)
    (D : castObservation src dst obs = Some out) :
    exists u, sem_cast v (scalarType src) (scalarType dst) m = Some u /\ representsScalar dst u out.
Proof.
  destruct src as [i|f], dst as [k|g], obs as [z|o]; cbn [castObservation] in D; try discriminate.
  - injection D as <-. destruct R as [B ->]. exists (intValue k (convertInt k z)).
    split; [apply int_cast_value, B|split; [apply convert_range|reflexivity]].
  - injection D as <-. destruct R as [B ->]. exists (floatFromInteger g z).
    split; [apply integer_float_cast, B|apply (floatFromInteger_value g i z B)].
  - destruct (floatToInt f k o) as [z|] eqn:V; [|discriminate]. injection D as <-.
    exists (intValue k z). split.
    + cbn [scalarType]. rewrite (float_integer_operation _ _ _ m _ R), V. reflexivity.
    + apply floatToInt_some in V as [n [_ [_ <-]]]. split; [apply convert_range|reflexivity].
Qed.

Theorem lowerScalar_correct t lookup le (M : integerMatches lookup le) ge e m obs
    (D : scalarMeaning lookup t = Some obs) :
    exists v, eval_expr ge e le m (lowerScalar t) v /\ representsScalar (scalarKind t) v obs.
Proof.
  revert obs D. induction t as [a|a|dst a IH]; intros obs D; cbn [scalarMeaning] in D.
  - destruct (intMeaning lookup a) as [z|] eqn:V; [|discriminate]. injection D as <-.
    destruct (lowerInteger_correct _ _ _ M ge e m _ V) as [R E]. exists (intValue (integerKind a) z). split; [exact E|split; [exact R|reflexivity]].
  - destruct (floatMeaning lookup a) as [o|] eqn:V; [|discriminate]. injection D as <-.
    destruct (lowerFloat_correct _ _ _ M ge e m _ V) as [[v E] O]. exists v. split; [exact E|apply O, E].
  - destruct (scalarMeaning lookup a) as [o|]; [|discriminate]. destruct (IH o eq_refl) as [v [E R]].
    destruct (castObservation_correct _ _ _ _ _ m R D) as [u [S U]]. exists u. split; [|exact U].
    eapply eval_Ecast; [exact E|]. rewrite lowerScalar_type. exact S.
Qed.

Definition ScalarWordCorrect w kind ast :=
  typeof ast = scalarType kind /\ forall lookup le, integerMatches lookup le -> forall ge e m obs,
    scalarWordValue lookup w = Some obs ->
    (exists v, eval_expr ge e le m ast v) /\
    forall v, eval_expr ge e le m ast v <-> representsScalar kind v obs.

Theorem scalarWord_correct w t (D : decodeScalar w = Some t) :
    ScalarWordCorrect w (scalarKind t) (lowerScalar t).
Proof.
  split; [apply lowerScalar_type|]. intros lookup le M ge e m obs V.
  unfold scalarWordValue in V. rewrite D in V. destruct (lowerScalar_correct _ _ _ M ge e m _ V) as [v [E R]].
  split; [eauto|]. intro u. split; intro H.
  - rewrite (proj1 (evaluation_unique ge e le m) _ _ H _ E). exact R.
  - rewrite (representsScalar_unique _ _ _ _ H R). exact E.
Qed.

Local Definition certifyDecodedScalar w d (D : decodeScalar w = d) :
    option { p : ScalarKind * expr | ScalarWordCorrect w (fst p) (snd p) } :=
  match d as result return decodeScalar w = result -> _ with
  | Some t => fun H => Some (exist _ (scalarKind t, lowerScalar t) (scalarWord_correct w t H))
  | None => fun _ => None end D.
Definition certifyScalarWord w := certifyDecodedScalar w (decodeScalar w) eq_refl.

Theorem certifyScalarWord_exact w :
    option_map (@proj1_sig _ _) (certifyScalarWord w) =
    option_map (fun t => (scalarKind t, lowerScalar t)) (decodeScalar w).
Proof.
  assert (project : forall d (D : decodeScalar w = d),
    option_map (@proj1_sig _ _) (certifyDecodedScalar w d D) =
    option_map (fun t => (scalarKind t, lowerScalar t)) d).
  { intros [t|] D; reflexivity. } apply project.
Qed.

Definition checkedScalarExpr {A} (P : A -> temp_env -> Prop) (value : A -> ScalarObservation)
    w t (syntax : decodeScalar w = Some t) (bindings : A -> N -> option (IntKind * Z))
    (initialized : forall x le, P x le -> integerMatches (bindings x) le)
    (defined : forall x le, P x le -> scalarWordValue (bindings x) w = Some (value x)) :
    { ast : expr | typeof ast = scalarType (scalarKind t) /\ forall x le, P x le -> forall ge e m,
      (exists v, eval_expr ge e le m ast v) /\
      forall v, eval_expr ge e le m ast v <-> representsScalar (scalarKind t) v (value x) }.
Proof.
  destruct (scalarWord_correct w t syntax) as [T C]. exists (lowerScalar t).
  split; [exact T|]. intros x le H ge e m. exact (C (bindings x) le (initialized x le H) ge e m _ (defined x le H)).
Defined.

(* Inputs include the definedness of each embedded integer or floating leaf.
   No assumption about the definedness of any cast in the chain is needed. *)
Fixpoint scalarInputsReady lookup t :=
  match t with
  | integerLeaf a => exists z, intMeaning lookup a = Some z
  | floatingLeaf a => exists obs, floatMeaning lookup a = Some obs
  | scalarCast _ a => scalarInputsReady lookup a end.

Local Definition supportedCast src dst :=
  match src, dst with scalarFloat _, scalarFloat _ => False | _, _ => True end.
Local Fixpoint supportedCasts t :=
  match t with
  | scalarCast dst a => supportedCasts a /\ supportedCast (scalarKind a) dst
  | _ => True end.

Local Lemma decoded_casts w t (D : decodeScalar w = Some t) : supportedCasts t.
Proof.
  unfold decodeScalar in D. revert t D. induction (letters w) as [|c cs IH]; intros t D; [discriminate|].
  cbn [decodeScalarChars] in D. destruct (sameN (byteCode c) 73).
  - destruct (decodeInt (fromLetters cs)); [injection D as <-; exact I|discriminate].
  - destruct (sameN (byteCode c) 70).
    + destruct (decodeFloat (fromLetters cs)); [injection D as <-; exact I|discriminate].
    + destruct (decodeScalarChars cs) as [a|] eqn:A; [|discriminate].
      pose proof (IH a eq_refl) as H. cbn [bind1] in D. unfold addScalarCast in D.
      destruct (scalarCastTag (byteCode c)) as [[k|fmt]|]; [| |discriminate].
      * injection D as <-. split; [exact H|destruct (scalarKind a); exact I].
      * unfold addFloatCast in D. destruct (scalarKind a) eqn:K; [|discriminate].
        injection D as <-. split; [exact H|unfold supportedCast; rewrite K; exact I].
Qed.

Local Lemma scalar_stuck t lookup le (M : integerMatches lookup le) ge e m
    (C : supportedCasts t) (Ready : scalarInputsReady lookup t) (D : scalarMeaning lookup t = None) :
    forall v, ~ eval_expr ge e le m (lowerScalar t) v.
Proof.
  induction t as [a|a|dst a IH].
  - destruct Ready as [z Z]. cbn [scalarMeaning] in D. rewrite Z in D. discriminate.
  - destruct Ready as [o O]. cbn [scalarMeaning] in D. rewrite O in D. discriminate.
  - destruct C as [CS S]. cbn [scalarMeaning] in D. intros v E. cbn [lowerScalar] in E. inversion E; subst.
    + destruct (scalarMeaning lookup a) as [o|] eqn:O.
      * destruct (lowerScalar_correct _ _ _ M ge e m o O) as [u [U R]].
        match goal with A : eval_expr _ _ _ _ (lowerScalar a) ?w, F : sem_cast ?w _ _ _ = Some _ |- _ =>
          let Q := fresh "Q" in pose proof (proj1 (evaluation_unique ge e le m) _ _ A _ U) as Q;
          rewrite Q, lowerScalar_type in F end.
        cbn [bind1] in D. destruct (scalarKind a) as [i|fmt], dst as [j|g], o as [z|obs];
          try contradiction; try discriminate.
        cbn [castObservation] in D. destruct (floatToInt fmt j obs) eqn:K; [discriminate|].
        pose proof (float_integer_operation fmt j u m obs R) as N. rewrite K in N. cbn [scalarType option_map] in *. congruence.
      * exact (IH CS Ready eq_refl _ H1).
    + match goal with L : eval_lvalue _ _ _ _ (Ecast _ _) _ _ _ |- _ => inversion L end.
Qed.

Theorem scalarWord_domain_exact w t (syntax : decodeScalar w = Some t) lookup le (M : integerMatches lookup le)
    ge e m (Ready : scalarInputsReady lookup t) v :
    eval_expr ge e le m (lowerScalar t) v <->
    exists obs, scalarWordValue lookup w = Some obs /\ representsScalar (scalarKind t) v obs.
Proof.
  pose proof (proj2 (scalarWord_correct w t syntax) lookup le M ge e m) as W.
  destruct (scalarWordValue lookup w) as [obs|] eqn:D.
  - destruct (W obs eq_refl) as [_ V]. rewrite V. split; [eauto|].
    intros [u [E R]]. injection E as <-. exact R.
  - unfold scalarWordValue in D. rewrite syntax in D.
    split; [intro E; exfalso; exact (scalar_stuck _ _ _ M _ _ _ (decoded_casts _ _ syntax) Ready D v E)|].
    intros [u [E R]]. discriminate.
Qed.
