From Stdlib Require Import ZArith.
From compcert Require Import Values Memory Ctypes Cop Clight.
From LeanCProof Require Import I32Model IntegerModel IntegerConversions Execution FloatModel
  FloatLiteral FloatInteger FloatExpr FloatToInteger FloatFormat FloatUnary IntegerArithmetic IntegerComparison FloatComparison FloatArithmetic FloatDivision.
Local Open Scope Z_scope.

Definition scalarType k := match k with scalarInt i => intType i | scalarFloat f => floatType f end.
Fixpoint lowerScalar t : expr :=
  match t with
  | integerLeaf a => lowerInteger a | floatingLeaf a => lowerFloat a
  | scalarCast dst a => Ecast (lowerScalar a) (scalarType dst)
  | scalarDivide l r => Ebinop Odiv (lowerScalar l) (lowerScalar r)
                               (scalarType (ringKind (scalarKind l) (scalarKind r)))
  | scalarRing op l r => Ebinop (ringOperator op) (lowerScalar l) (lowerScalar r)
                                (scalarType (ringKind (scalarKind l) (scalarKind r)))
  | scalarCompare op l r => Ebinop (comparisonOperator op) (lowerScalar l) (lowerScalar r) (intType s32)
  | scalarUnary op a => Eunop (floatUnaryOperator op) (lowerScalar a) (scalarType (unaryKind op (scalarKind a))) end.

Lemma lowerScalar_type t : typeof (lowerScalar t) = scalarType (scalarKind t).
Proof. destruct t; try reflexivity; [apply lowerInteger_type|apply lowerFloat_type]. Qed.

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
  - injection D as <-. exact (float_format_cast f g v o m R).
Qed.

Lemma unaryObservation_correct op src obs out v m (R : representsScalar src v obs)
    (D : unaryObservation op src obs = Some out) :
    exists u, sem_unary_operation (floatUnaryOperator op) v (scalarType src) m = Some u /\
              representsScalar (unaryKind op src) u out.
Proof.
  destruct src as [i|f], obs as [z|o]; try discriminate. injection D as <-.
  destruct op.
  - exact (float_neg_correct _ _ _ m R).
  - exists (intValue s32 (notFloat f o)). split; [apply float_not_correct, R|].
    split; [apply truth_range|reflexivity].
Qed.

Lemma compareObservation_correct ce m op a b x y ox oy out
    (X : representsScalar a x ox) (Y : representsScalar b y oy)
    (D : compareObservation op a b ox oy = Some out) :
    exists u, sem_binary_operation ce (comparisonOperator op) x (scalarType a) y (scalarType b) m = Some u /\
              representsScalar (scalarInt s32) u out.
Proof.
  destruct a as [i|f], b as [j|g], ox as [z|l], oy as [w|r]; try discriminate.
  injection D as <-. exists (intValue s32 (compareFormats op f g l r)).
  split; [exact (float_comparison_formats ce m op f g x y l r X Y)|].
  split; [apply truth_range|reflexivity].
Qed.

Lemma ringObservation_correct ce m op a b x y ox oy out
    (X : representsScalar a x ox) (Y : representsScalar b y oy)
    (D : ringObservation op a b ox oy = Some out) :
    exists u, sem_binary_operation ce (ringOperator op) x (scalarType a) y (scalarType b) m = Some u /\
              representsScalar (ringKind a b) u out.
Proof.
  destruct a as [i|f], b as [j|g], ox as [z|l], oy as [w|r]; try discriminate.
  injection D as <-. exact (float_ring_formats ce m op f g x y l r X Y).
Qed.

Lemma divisionObservation_correct ce m a b x y ox oy out
    (X : representsScalar a x ox) (Y : representsScalar b y oy)
    (D : arithmeticObservation floatQuotientFormats a b ox oy = Some out) :
    exists u, sem_binary_operation ce Odiv x (scalarType a) y (scalarType b) m = Some u /\
              representsScalar (ringKind a b) u out.
Proof.
  destruct a as [i|f], b as [j|g], ox as [z|l], oy as [w|r]; try discriminate.
  injection D as <-. exact (float_division_formats ce m f g x y l r X Y).
Qed.

Theorem lowerScalar_correct t lookup le (M : integerMatches lookup le) ge e m obs
    (D : scalarMeaning lookup t = Some obs) :
    exists v, eval_expr ge e le m (lowerScalar t) v /\ representsScalar (scalarKind t) v obs.
Proof.
  revert obs D. induction t as [a|a|dst a IH|op a IH|op l IL r IR|op l IL r IR|l IL r IR]; intros obs D; cbn [scalarMeaning] in D.
  { destruct (intMeaning lookup a) as [z|] eqn:V; [|discriminate]. injection D as <-.
    destruct (lowerInteger_correct _ _ _ M ge e m _ V) as [R E]. exists (intValue (integerKind a) z). split; [exact E|split; [exact R|reflexivity]]. }
  { destruct (floatMeaning lookup a) as [o|] eqn:V; [|discriminate]. injection D as <-.
    destruct (lowerFloat_correct _ _ _ M ge e m _ V) as [[v E] O]. exists v. split; [exact E|apply O, E]. }
  { destruct (scalarMeaning lookup a) as [o|]; [|discriminate]. destruct (IH o eq_refl) as [v [E R]].
    destruct (castObservation_correct _ _ _ _ _ m R D) as [u [S U]]. exists u. split; [|exact U].
    eapply eval_Ecast; [exact E|]. rewrite lowerScalar_type. exact S. }
  { destruct (scalarMeaning lookup a) as [o|]; [|discriminate]. destruct (IH o eq_refl) as [v [E R]].
    destruct (unaryObservation_correct _ _ _ _ _ m R D) as [u [S U]]. exists u. split; [|exact U].
    eapply eval_Eunop; [exact E|]. rewrite lowerScalar_type. exact S. }
  all: destruct (scalarMeaning lookup l) as [x|], (scalarMeaning lookup r) as [y|]; try discriminate;
       destruct (IL _ eq_refl) as [vl [EL X]]; destruct (IR _ eq_refl) as [vr [ER Y]].
  all: first [destruct (compareObservation_correct (Clight.genv_cenv ge) m op _ _ _ _ _ _ _ X Y D) as [v [S R]]
             |destruct (ringObservation_correct (Clight.genv_cenv ge) m op _ _ _ _ _ _ _ X Y D) as [v [S R]]
             |destruct (divisionObservation_correct (Clight.genv_cenv ge) m _ _ _ _ _ _ _ X Y D) as [v [S R]]];
       exists v; split; [|exact R]; eapply eval_Ebinop; [exact EL|exact ER|]; rewrite !lowerScalar_type; exact S.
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
  | scalarCompare _ l r | scalarRing _ l r | scalarDivide l r => scalarInputsReady lookup l /\ scalarInputsReady lookup r
  | scalarCast _ a | scalarUnary _ a => scalarInputsReady lookup a end.

Local Fixpoint scalarTyped t : Prop :=
  match t with
  | integerLeaf _ | floatingLeaf _ => True
  | scalarCast _ a => scalarTyped a
  | scalarCompare _ l r | scalarRing _ l r | scalarDivide l r => scalarTyped l /\ scalarTyped r /\
      exists f g, scalarKind l = scalarFloat f /\ scalarKind r = scalarFloat g
  | scalarUnary _ a => scalarTyped a /\ exists fmt, scalarKind a = scalarFloat fmt end.

Local Lemma addFloatUnary_typed op a t (H : scalarTyped a) (D : addFloatUnary op a = Some t) : scalarTyped t.
Proof.
  unfold addFloatUnary in D. destruct (scalarKind a) eqn:K; [discriminate|].
  injection D as <-. split; eauto.
Qed.
Local Lemma addScalarOp_typed c a t (H : scalarTyped a) (D : addScalarOp c a = Some t) : scalarTyped t.
Proof.
  unfold addScalarOp in D.
  destruct (sameN c 78); [eapply addFloatUnary_typed; eassumption|].
  destruct (sameN c 33); [eapply addFloatUnary_typed; eassumption|].
  unfold addScalarCast in D. destruct (scalarCastTag c); [injection D as <-; exact H|discriminate].
Qed.

Local Lemma packet_pair_typed node x y t
    (L : forall l, x = Some l -> scalarTyped l) (R : forall r, y = Some r -> scalarTyped r)
    (T : forall l r, scalarTyped l -> scalarTyped r ->
         (exists f g, scalarKind l = scalarFloat f /\ scalarKind r = scalarFloat g) -> scalarTyped (node l r))
    (D : bind2 (addFloatBinary node) x y = Some t) : scalarTyped t.
Proof.
  destruct x as [l|], y as [r|]; try discriminate. cbn [bind2] in D. unfold addFloatBinary in D.
  destruct (scalarKind l) eqn:F, (scalarKind r) eqn:G; try discriminate.
  injection D as <-. apply T; eauto.
Qed.

Local Lemma decodeScalarPacket_typed p t (D : decodeScalarPacket p = Some t) : scalarTyped t.
Proof.
  revert t D. induction p; intros t D; cbn [decodeScalarPacket] in D; try discriminate.
  - refine (packet_pair_typed _ _ _ _ IHp1 IHp2 _ D). cbn [scalarTyped]; intuition.
  - destruct op; [|discriminate]. refine (packet_pair_typed _ _ _ _ IHp1 IHp2 _ D). cbn [scalarTyped]; intuition.
  - destruct op; [injection D as <-; exact Logic.I|discriminate|discriminate].
  - destruct op, p1; try discriminate; destruct k; try discriminate.
    + unfold packetFloatLeaf in D. destruct (readFloatNode (tagNumber z) p2); [injection D as <-; exact Logic.I|discriminate].
    + destruct (decodeScalarPacket p2) eqn:P; [|discriminate]. eapply addScalarOp_typed; [apply IHp2; reflexivity|exact D].
  - refine (packet_pair_typed _ _ _ _ IHp1 IHp2 _ D). cbn [scalarTyped]; intuition.
Qed.

Local Lemma decode_scalarTyped w t (D : decodeScalar w = Some t) : scalarTyped t.
Proof.
  unfold decodeScalar in D. remember (letters w) as cs. clear Heqcs w.
  revert t D. induction cs as [|c rest IH]; intros t D; cbn [decodeScalarChars] in D; [discriminate|].
  destruct (sameN (byteCode c) 73) eqn:I.
  - destruct (decodeInt (fromLetters rest)); [injection D as <-; exact Logic.I|discriminate].
  - destruct (sameN (byteCode c) 70).
    + destruct (decodeFloat (fromLetters rest)); [injection D as <-; exact Logic.I|discriminate].
    + destruct (sameN (byteCode c) 66).
      * destruct (decodeInt (fromLetters rest)); [eapply decodeScalarPacket_typed; exact D|discriminate].
      * destruct (decodeScalarChars rest) as [a|]; [|discriminate].
        eapply addScalarOp_typed; [apply IH; reflexivity|exact D].
Qed.

Local Lemma scalar_stuck t lookup le (M : integerMatches lookup le) ge e m
    (Typed : scalarTyped t) (Ready : scalarInputsReady lookup t) (D : scalarMeaning lookup t = None) :
    forall v, ~ eval_expr ge e le m (lowerScalar t) v.
Proof.
  induction t as [a|a|dst a IH|op a IH|op l IL r IR|op l IL r IR|l IL r IR].
  { destruct Ready as [z Z]. cbn [scalarMeaning] in D. rewrite Z in D. discriminate. }
  { destruct Ready as [o O]. cbn [scalarMeaning] in D. rewrite O in D. discriminate. }
  { cbn [scalarMeaning] in D. intros v E. cbn [lowerScalar] in E. inversion E; subst.
    + destruct (scalarMeaning lookup a) as [o|] eqn:O.
      * destruct (lowerScalar_correct _ _ _ M ge e m o O) as [u [U R]].
        match goal with A : eval_expr _ _ _ _ (lowerScalar a) ?w, F : sem_cast ?w _ _ _ = Some _ |- _ =>
          let Q := fresh "Q" in pose proof (proj1 (evaluation_unique ge e le m) _ _ A _ U) as Q;
          rewrite Q, lowerScalar_type in F end.
        cbn [bind1] in D. destruct (scalarKind a) as [i|fmt], dst as [j|g], o as [z|obs];
          try contradiction; try discriminate.
        cbn [castObservation] in D. destruct (floatToInt fmt j obs) eqn:K; [discriminate|].
        pose proof (float_integer_operation fmt j u m obs R) as N. rewrite K in N. cbn [scalarType option_map] in *. congruence.
      * exact (IH Typed Ready eq_refl _ H1).
    + match goal with L : eval_lvalue _ _ _ _ (Ecast _ _) _ _ _ |- _ => inversion L end. }
  { destruct Typed as [T [f F]]. cbn [scalarMeaning] in D. rewrite F in D.
    destruct (scalarMeaning lookup a) as [o|] eqn:A.
    + destruct (lowerScalar_correct _ _ _ M ge e m _ A) as [u [_ R]]. rewrite F in R.
      destruct o; [contradiction|discriminate].
    + intros v E. cbn [lowerScalar] in E. inversion E; subst.
      * eapply IH; eauto.
      * match goal with L : eval_lvalue _ _ _ _ (Eunop _ _ _) _ _ _ |- _ => inversion L end. }
  all: destruct Typed as [TL [TR [f [g [FL FR]]]]]; destruct Ready as [RL RR];
       intros v E; cbn [lowerScalar] in E; inversion E; subst;
       try solve [match goal with H : eval_lvalue _ _ _ _ (Ebinop _ _ _ _) _ _ _ |- _ => inversion H end].
  all: cbn [scalarMeaning] in D; rewrite FL, FR in D;
       destruct (scalarMeaning lookup l) as [x|] eqn:L; [|eapply IL; eauto];
       destruct (scalarMeaning lookup r) as [y|] eqn:R; [|eapply IR; eauto];
       destruct (lowerScalar_correct _ _ _ M ge e m _ L) as [vl [_ X]];
       destruct (lowerScalar_correct _ _ _ M ge e m _ R) as [vr [_ Y]];
       rewrite FL in X; rewrite FR in Y; destruct x,y; contradiction || discriminate.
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
    split; [intro E; exfalso; exact (scalar_stuck _ _ _ M _ _ _ (decode_scalarTyped _ _ syntax) Ready D v E)|].
    intros [u [E R]]. discriminate.
Qed.
