From Stdlib Require Import ZArith Lia.
From compcert Require Import Coqlib Integers Values Memory Ctypes Cop Clight.
From LeanCProof Require Import I32Model IntegerModel IntegerValues IntegerArithmetic.
Local Open Scope Z_scope.

Definition comparisonOperator op := match op with
  | equalTo => Oeq | differentFrom => One | lessThan => Olt | atMost => Ole
  | greaterThan => Ogt | atLeast => Oge end.
Definition comparisonCondition op := match op with
  | equalTo => Ceq | differentFrom => Cne | lessThan => Clt | atMost => Cle
  | greaterThan => Cgt | atLeast => Cge end.

Local Lemma comparison_sem ce m op a b x y :
  sem_binary_operation ce (comparisonOperator op) x (intType a) y (intType b) m =
  sem_cmp (comparisonCondition op) x (intType a) y (intType b) m.
Proof. destruct op; reflexivity. Qed.

Local Lemma cmp_class a b : classify_cmp (intType a) (intType b) = cmp_default.
Proof. destruct a,b; reflexivity. Qed.

Local Lemma less_bool x y : (if zlt x y then true else false) = Z.ltb x y.
Proof. destruct (zlt x y); symmetry; [apply Z.ltb_lt|apply Z.ltb_ge]; lia. Qed.

Lemma truth_repr b : Val.of_bool b = intValue s32 (truthInt b).
Proof. destruct b; reflexivity. Qed.
Lemma truth_range b : inRange s32 (truthInt b).
Proof. destruct b; cbv [inRange truthInt lowerBound span zneg]; lia. Qed.

Theorem comparison_correct ce m op a b x y (X : inRange a x) (Y : inRange b y) :
  sem_binary_operation ce (comparisonOperator op) (intValue a x) (intType a) (intValue b y) (intType b) m =
    Some (intValue s32 (compareAt op (commonInt a b) x y)).
Proof.
  rewrite comparison_sem. unfold sem_cmp. rewrite cmp_class. unfold sem_binarith.
  set (k := commonInt a b). pose proof (common_promoted a b) as P. fold k in P.
  destruct (usual_conversion_values a b x y m X Y) as [_ [CA CB]]. fold k in CA, CB.
  rewrite CA, CB, common_class; fold k. unfold compareAt.
  pose proof (observe_repr k _ (convert_range k x)) as RX.
  pose proof (observe_repr k _ (convert_range k y)) as RY.
  set (u := convertInt k x) in *. set (v := convertInt k y) in *.
  destruct k; try discriminate; cbn [intClass intValue observeInt] in RX, RY |- *;
    injection RX as RX; injection RY as RY; rewrite truth_repr;
    apply (f_equal (fun test => Some (intValue s32 (truthInt test))));
    lazymatch type of RX with
    | ?read (Int.repr _) = _ => pose proof (repr_eqb Int.repr read Int.eq Int.eq_spec u v RX RY) as E
    | ?read (Int64.repr _) = _ => pose proof (repr_eqb Int64.repr read Int64.eq Int64.eq_spec u v RX RY) as E
    end;
    destruct op; cbn [comparisonCondition compareValues Int.cmp Int.cmpu Int64.cmp Int64.cmpu sameZ lessZ leZ boolNot];
    first [rewrite E; reflexivity |
      unfold Int.lt, Int.ltu, Int64.lt, Int64.ltu; rewrite RX, RY, less_bool;
      first [reflexivity | apply Bool.eq_true_iff_eq; rewrite Bool.negb_true_iff, Z.ltb_ge, Z.leb_le; lia]].
Qed.

Theorem comparison_is_boolean op k x y :
  compareAt op k x y = 0 \/ compareAt op k x y = 1.
Proof. unfold compareAt. destruct (compareValues _ _ _); cbn [truthInt]; auto. Qed.
