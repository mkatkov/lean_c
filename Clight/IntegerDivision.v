From Stdlib Require Import ZArith Lia.
From compcert Require Import Integers Values Memory Ctypes Cop Clight.
From LeanCProof Require Import I32Model IntegerModel IntegerValues IntegerArithmetic Execution.
Local Open Scope Z_scope.

Definition divisionOperator op := match op with quotient => Odiv | remainder => Omod end.

Lemma division_safe k x y : invalidDiv k x y = false <->
  y <> 0 /\ (x <> lowerBound k \/ y <> -1).
Proof.
  unfold invalidDiv, either, both, sameZ, zeroZ, zneg.
  rewrite Bool.orb_false_iff, Bool.andb_false_iff, !Z.eqb_neq. reflexivity.
Qed.

Local Lemma signed_div_bounds h x y (B : 0 < h) (X : -h <= x < h) (Y : -h <= y < h)
    (NZ : y <> 0) (S : x <> -h \/ y <> -1) :
  (-h <= Z.quot x y < h) /\ (-h <= Z.rem x y < h).
Proof.
  split.
  - destruct (Z.eq_dec y 1) as [->|NP]; [rewrite Z.quot_1_r; lia|].
    destruct (Z.eq_dec y (-1)) as [->|NM].
    { replace (-1) with (- (1)) by reflexivity. rewrite Z.quot_opp_r, Z.quot_1_r; lia. }
    destruct (Z.eq_dec x 0) as [->|NX]; [rewrite Z.quot_0_l; lia|].
    pose proof (Z.div_lt (Z.abs x) (Z.abs y) ltac:(lia) ltac:(lia)) as Q.
    rewrite <- Z.quot_div_nonneg, Z.quot_abs in Q by lia. lia.
  - pose proof (Z.rem_bound_abs x y NZ). lia.
Qed.

Local Lemma unsigned_div_bounds h x y (X : 0 <= x < h) (Y : 0 <= y < h) (NZ : y <> 0) :
  (0 <= Z.quot x y < h) /\ (0 <= Z.rem x y < h).
Proof.
  pose proof (Z.rem_bound_pos x y ltac:(lia) ltac:(lia)).
  pose proof (Z.quot_pos x y ltac:(lia) ltac:(lia)).
  pose proof (Z.quot_le_upper_bound x y x ltac:(lia) ltac:(nia)). lia.
Qed.

Lemma division_range op k x y (X : inRange k x) (Y : inRange k y)
    (safe : invalidDiv k x y = false) : inRange k (divValue op x y).
Proof.
  apply division_safe in safe as [NZ S].
  destruct k; cbv [inRange lowerBound span zneg] in *;
    lazymatch type of X with
    | 0 <= _ < ?h => pose proof (unsigned_div_bounds h x y X Y NZ) as B
    | _ <= _ < ?bound =>
      let h := eval vm_compute in bound in
      pose proof (signed_div_bounds h x y ltac:(lia) X Y NZ S) as B
    end;
    destruct op; cbn [divValue zquot zrem]; tauto.
Qed.

(* The same equality test works for both word sizes and either signedness
   once reading a represented integer gives back its mathematical value. *)
Local Lemma repr_eqb {V : Type} (repr : Z -> V) (read : V -> Z) (eqb : V -> V -> bool)
    (test : forall i j, if eqb i j then i = j else i <> j) x y
    (X : read (repr x) = x) (Y : read (repr y) = y) :
  eqb (repr x) (repr y) = Z.eqb x y.
Proof.
  specialize (test (repr x) (repr y)). destruct (eqb (repr x) (repr y)).
  - symmetry. apply Z.eqb_eq. rewrite <- X, <- Y, test. reflexivity.
  - symmetry. apply Z.eqb_neq. intros ->. contradiction.
Qed.

Theorem division_operation_exact ce m op a b x y (X : inRange a x) (Y : inRange b y) :
  let k := commonInt a b in
  sem_binary_operation ce (divisionOperator op) (intValue a x) (intType a) (intValue b y) (intType b) m =
    option_map (intValue k) (divisionAt op k x y).
Proof.
  cbv zeta. set (k := commonInt a b). pose proof (common_promoted a b) as P. fold k in P.
  destruct (usual_conversion_values a b x y m X Y) as [_ [CA CB]]. fold k in CA, CB.
  pose proof (convert_range k x) as U. pose proof (convert_range k y) as V.
  unfold divisionAt. set (u := convertInt k x) in *. set (v := convertInt k y) in *.
  pose proof (observe_repr _ _ U) as RU. pose proof (observe_repr _ _ V) as RV.
  destruct op; cbn [divisionOperator sem_binary_operation]; unfold sem_div, sem_mod, sem_binarith;
    rewrite CA, CB, common_class; fold k; destruct k; try discriminate;
    cbn [intClass intValue observeInt] in RU, RV |- *; injection RU as RU; injection RV as RV;
    cbv [inRange lowerBound span zneg] in U, V;
    unfold divideValues, invalidDiv, either, both, zeroZ, sameZ, zneg;
    cbn [lowerBound]; unfold Int.zero, Int64.zero, Int.mone, Int64.mone;
    first [rewrite (repr_eqb _ Int.signed _ Int.eq_spec v 0 RV eq_refl)
          |rewrite (repr_eqb _ Int.unsigned _ Int.eq_spec v 0 RV eq_refl)
          |rewrite (repr_eqb _ Int64.signed _ Int64.eq_spec v 0 RV eq_refl)
          |rewrite (repr_eqb _ Int64.unsigned _ Int64.eq_spec v 0 RV eq_refl)];
    change (Z.opp 1) with (-1);
    first [rewrite (repr_eqb _ Int.signed _ Int.eq_spec u Int.min_signed RU eq_refl),
                   (repr_eqb _ Int.signed _ Int.eq_spec v (-1) RV eq_refl)
          |rewrite (repr_eqb _ Int64.signed _ Int64.eq_spec u Int64.min_signed RU eq_refl),
                   (repr_eqb _ Int64.signed _ Int64.eq_spec v (-1) RV eq_refl)
          |rewrite (proj2 (Z.eqb_neq v (-1)) ltac:(lia)), Bool.andb_false_r, Bool.orb_false_r];
    change Int.min_signed with (-2147483648); change (zneg 2147483648) with (-2147483648);
    change Int64.min_signed with (-9223372036854775808); change (zneg 9223372036854775808) with (-9223372036854775808);
    match goal with |- (if ?guard then _ else _) = _ => destruct guard eqn:G end;
    first [reflexivity |
      cbn [option_map intValue divValue zquot zrem]; unfold Int.divs, Int.mods, Int.divu, Int.modu,
         Int64.divs, Int64.mods, Int64.divu, Int64.modu; rewrite RU, RV;
      first [reflexivity | rewrite Z.quot_div_nonneg by (apply Z.eqb_neq in G; lia); reflexivity
                         | rewrite Z.rem_mod_nonneg by (apply Z.eqb_neq in G; lia); reflexivity]].
Qed.

Theorem division_operation_correct ce m op a b x y z
    (X : inRange a x) (Y : inRange b y) (D : divisionAt op (commonInt a b) x y = Some z) :
  inRange (commonInt a b) z /\
  sem_binary_operation ce (divisionOperator op) (intValue a x) (intType a) (intValue b y) (intType b) m =
    Some (intValue (commonInt a b) z).
Proof.
  split.
  - unfold divisionAt, divideValues in D. destruct (invalidDiv _ _ _) eqn:G; inversion D; subst.
    apply division_range; [apply convert_range|apply convert_range|exact G].
  - rewrite division_operation_exact, D by assumption. reflexivity.
Qed.

(* Once both operands have values, this characterizes every evaluation,
   including the absence of a target result on the two exceptional inputs. *)
Theorem division_expression_exact ge e le m op a b l r x y
    (TL : typeof l = intType a) (TR : typeof r = intType b)
    (X : inRange a x) (Y : inRange b y)
    (L : eval_expr ge e le m l (intValue a x)) (R : eval_expr ge e le m r (intValue b y)) :
  let k := commonInt a b in forall v,
    eval_expr ge e le m (Ebinop (divisionOperator op) l r (intType k)) v <->
    option_map (intValue k) (divisionAt op k x y) = Some v.
Proof.
  cbv zeta. intros v. rewrite <- (division_operation_exact ge m op a b x y X Y).
  split.
  - intro E. inversion E; subst.
    + match goal with S : sem_binary_operation _ _ ?vl _ ?vr _ _ = _ |- _ =>
        assert (A : intValue a x = vl) by (eapply (proj1 (evaluation_unique ge e le m)); [exact L|assumption]);
        assert (B : intValue b y = vr) by (eapply (proj1 (evaluation_unique ge e le m)); [exact R|assumption]);
        rewrite A, B, <- TL, <- TR; exact S end.
    + match goal with H : eval_lvalue _ _ _ _ (Ebinop _ _ _ _) _ _ _ |- _ => inversion H end.
  - intro S. eapply eval_Ebinop; [exact L|exact R|]. rewrite TL, TR. exact S.
Qed.
