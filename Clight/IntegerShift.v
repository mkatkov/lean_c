From Stdlib Require Import ZArith Lia.
From compcert Require Import Coqlib Integers Values Memory Ctypes Cop Clight Clightdefs.
From LeanCProof Require Import I32Model IntegerModel IntegerValues IntegerArithmetic.
Local Open Scope Z_scope.

Definition shiftOperator op := match op with shiftLeft => Oshl | shiftRight => Oshr end.

Lemma count_valid k n : countOK k n = true <-> 0 <= n < width k.
Proof. unfold countOK, both, lessZ, leZ. rewrite Bool.andb_true_iff, Z.leb_le, Z.ltb_lt. reflexivity. Qed.

Lemma scale_two_p n (N : 0 <= n) : shiftScale n = two_p n.
Proof. unfold shiftScale, toZ, powerTwo, naturalBits. rewrite N2Z.inj_pow, Z2N.id, two_p_equiv by exact N. reflexivity. Qed.

Local Lemma promoted_range k x (X : inRange k x) : inRange (promoteInt k) x.
Proof. rewrite <- (promotion_value k x X). apply convert_range. Qed.

Lemma shift_right_range k x n (X : inRange k x) (N : 0 <= n) : inRange k (x / shiftScale n).
Proof.
  pose proof (two_p_gt_ZERO n N) as P. rewrite <- (scale_two_p _ N) in P.
  assert (L : lowerBound k <= 0) by (destruct k; cbv [lowerBound zneg]; lia).
  assert (H : 0 < lowerBound k + span k) by (destruct k; cbv [lowerBound zneg span]; lia).
  unfold inRange in *. split; [apply Z.div_le_lower_bound|apply Z.div_lt_upper_bound]; nia.
Qed.

Local Lemma count32 n limit (N : 0 <= n < limit) (L : limit <= Int.max_unsigned) :
  Int.ltu (Int.repr n) (Int.repr limit) = true.
Proof. unfold Int.ltu. rewrite !Int.unsigned_repr by lia. apply zlt_true. lia. Qed.
Local Lemma count64 n limit (N : 0 <= n < limit) (L : limit <= Int64.max_unsigned) :
  Int64.ltu (Int64.repr n) (Int64.repr limit) = true.
Proof. unfold Int64.ltu. rewrite !Int64.unsigned_repr by lia. apply zlt_true. lia. Qed.

Local Definition shift32 op sg x n :=
  match op with
  | shiftLeft => Int.shl x n
  | shiftRight => match sg with Signed => Int.shr x n | Unsigned => Int.shru x n end end.
Local Definition shift64 op sg x n :=
  match op with
  | shiftLeft => Int64.shl x n
  | shiftRight => match sg with Signed => Int64.shr x n | Unsigned => Int64.shru x n end end.
Local Definition shifted op k x n :=
  match k with
  | s64 => Vlong (shift64 op Signed (Int64.repr x) (Int64.repr n))
  | u64 => Vlong (shift64 op Unsigned (Int64.repr x) (Int64.repr n))
  | u32 => Vint (shift32 op Unsigned (Int.repr x) (Int.repr n))
  | _ => Vint (shift32 op Signed (Int.repr x) (Int.repr n)) end.

(* The promoted left operand determines the count bound. CompCert still
   inspects the count at its own register width, including a long count with
   an int left operand. *)
Local Lemma shift_machine ce m op a b x n (N : 0 <= n < width (promoteInt a)) :
  sem_binary_operation ce (shiftOperator op) (intValue a x) (intType a) (intValue b n) (intType b) m =
    Some (shifted op (promoteInt a) x n).
Proof.
  assert (L : n < 64) by (destruct a; cbn [width promoteInt] in N; lia).
  assert (S : 0 <= n) by lia.
  assert (I : Int.unsigned (Int.repr n) = n) by (apply Int.unsigned_repr; change (0 <= n <= 4294967295); lia).
  assert (J : Int64.unsigned (Int64.repr n) = n) by (apply Int64.unsigned_repr; change (0 <= n <= 18446744073709551615); lia).
  destruct op,a,b; cbn [width promoteInt] in N;
    cbv [shiftOperator sem_binary_operation sem_shl sem_shr sem_shift classify_shift typeconv
         intType intValue tschar tuchar tshort tushort tint tuint tlong tulong];
    change Int.iwordsize with (Int.repr 32); change Int64.iwordsize' with (Int.repr 64);
    change Int64.iwordsize with (Int64.repr 64);
    first [rewrite count32 by (exact N || (vm_compute; discriminate))
          |rewrite count64 by (exact N || (vm_compute; discriminate))];
    unfold Int64.loword; try rewrite I; try rewrite J; reflexivity.
Qed.

Local Lemma shl32_value x n (I : Int.unsigned (Int.repr n) = n) (N : 0 <= n) :
  Int.shl (Int.repr x) (Int.repr n) = Int.repr (x * shiftScale n).
Proof.
  rewrite Int.shl_mul_two_p, I, <- scale_two_p by exact N. unfold Int.mul.
  apply Int.eqm_samerepr, Int.eqm_mult; apply Int.eqm_sym, Int.eqm_unsigned_repr.
Qed.
Local Lemma shl64_value x n (I : Int64.unsigned (Int64.repr n) = n) (N : 0 <= n) :
  Int64.shl (Int64.repr x) (Int64.repr n) = Int64.repr (x * shiftScale n).
Proof.
  rewrite Int64.shl_mul_two_p, I, <- scale_two_p by exact N. unfold Int64.mul.
  apply Int64.eqm_samerepr, Int64.eqm_mult; apply Int64.eqm_sym, Int64.eqm_unsigned_repr.
Qed.

Theorem shift_operation_correct ce m op a b x n z (X : inRange a x)
    (D : shiftAt op (promoteInt a) x n = Some z) :
  let k := promoteInt a in inRange k z /\
    sem_binary_operation ce (shiftOperator op) (intValue a x) (intType a) (intValue b n) (intType b) m =
      Some (intValue k z).
Proof.
  cbv zeta. unfold shiftAt in D. destruct (countOK (promoteInt a) n) eqn:N; [|discriminate].
  apply count_valid in N. rewrite shift_machine by exact N.
  pose proof (promoted_range _ _ X) as R. set (k := promoteInt a) in *.
  assert (P : promoteInt k = k) by (unfold k; destruct a; reflexivity).
  assert (L : n < 64) by (destruct k; cbn [width] in N; lia).
  assert (I : Int.unsigned (Int.repr n) = n) by (apply Int.unsigned_repr; change (0 <= n <= 4294967295); lia).
  assert (J : Int64.unsigned (Int64.repr n) = n) by (apply Int64.unsigned_repr; change (0 <= n <= 18446744073709551615); lia).
  destruct op; cbn [shiftValues] in D.
  - destruct (leZ 0 x); [|discriminate]. destruct (finish_promoted _ _ _ P D) as [B V].
    split; [exact B|]. rewrite <- V. destruct k; try discriminate; cbn [shifted shift32 shift64 intValue];
      first [rewrite shl32_value by (exact I || lia)|rewrite shl64_value by (exact J || lia)]; reflexivity.
  - injection D as <-. split; [apply shift_right_range; [exact R|lia]|].
    pose proof (observe_repr _ _ R) as H. destruct k; try discriminate;
      cbn [observeInt intValue] in H; injection H as H; cbn [shifted shift32 shift64 intValue];
      first [rewrite Int.shr_div_two_p, I, H |rewrite Int.shru_div_two_p, I, H
            |rewrite Int64.shr_div_two_p, J, H |rewrite Int64.shru_div_two_p, J, H];
      rewrite <- scale_two_p by lia; reflexivity.
Qed.
