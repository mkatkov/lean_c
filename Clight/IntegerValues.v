From Stdlib Require Import ZArith Lia.
From compcert Require Import Coqlib Maps Zbits Integers Values Memory Ctypes Cop Clight Clightdefs.
From LeanCProof Require Import I32Model IntegerModel Execution.
Local Open Scope Z_scope.

Theorem floorPair_exact x y q r :
  floorPair x y q r = true <-> floorDiv x y = q /\ zmod x y = r.
Proof.
  unfold floorPair, floorDiv, zmod, zeroZ, sameZ, lessZ, leZ, both, zadd, zmul.
  destruct (y =? 0) eqn:Y.
  - apply Z.eqb_eq in Y. subst y. rewrite Bool.andb_true_iff, !Z.eqb_eq.
    rewrite Zdiv_0_r, Zmod_0_r. intuition congruence.
  - apply Z.eqb_neq in Y.
    assert (B : (if 0 <? y then (0 <=? r) && (r <? y) else (y <? r) && (r <=? 0))%bool = true <->
      (0 <= r < y \/ y < r <= 0)).
    { destruct (0 <? y) eqn:P; rewrite Bool.andb_true_iff, Z.leb_le, Z.ltb_lt;
        [apply Z.ltb_lt in P|apply Z.ltb_ge in P]; lia. }
    rewrite Bool.andb_true_iff, Z.eqb_eq, B. split.
    + intros [E Bound]. split; symmetry.
      * apply (Z.div_unique x y q r); [exact Bound|lia].
      * apply (Z.mod_unique x y q r); [exact Bound|lia].
    + intros [<- <-]. split.
      * pose proof (Z.div_mod x y Y). lia.
      * destruct (Z_lt_ge_dec 0 y); [left; apply Z.mod_pos_bound|right; apply Z.mod_neg_bound]; lia.
Qed.

Definition intType (k : IntKind) :=
  match k with
  | s8 => tschar | u8 => tuchar | s16 => tshort | u16 => tushort
  | s32 => tint | u32 => tuint | s64 => tlong | u64 => tulong
  end.

Lemma char_type : ArithConv.proj_type (ArithConv.I ArithConv.Char) = intType u8.
Proof. reflexivity. Qed.

Definition intValue (k : IntKind) (z : Z) :=
  match k with s64 | u64 => Vlong (Int64.repr z) | _ => Vint (Int.repr z) end.

Definition inRange k z := lowerBound k <= z < lowerBound k + span k.

Lemma span_pos k : 0 < span k.
Proof. destruct k; reflexivity. Qed.

Theorem convert_range k z : inRange k (convertInt k z).
Proof.
  unfold inRange, convertInt, zadd, zsub, zmod.
  pose proof (Z.mod_pos_bound (z - lowerBound k) _ (span_pos k)). lia.
Qed.

Theorem convert_preserves k z : inRange k z -> convertInt k z = z.
Proof. unfold inRange, convertInt, zadd, zsub, zmod. intros H. rewrite Z.mod_small by lia. lia. Qed.

Lemma convert_congruent k z : eqmod (span k) z (convertInt k z).
Proof.
  destruct (eqmod_mod (span k) ltac:(pose proof (span_pos k); lia) (z - lowerBound k)) as [q H].
  exists q. unfold convertInt, zadd, zsub, zmod. lia.
Qed.

Lemma convert_unique k z v : inRange k v -> eqmod (span k) z v -> v = convertInt k z.
Proof.
  intros B E. pose proof (convert_range k z) as C.
  assert (H : eqmod (span k) (v - lowerBound k) (convertInt k z - lowerBound k)).
  { apply eqmod_sub; [|apply eqmod_refl].
    eapply eqmod_trans; [apply eqmod_sym; exact E|apply convert_congruent]. }
  unfold inRange in *. apply eqmod_small_eq in H; lia.
Qed.

Theorem promotion_type k : typeconv (intType k) = intType (promoteInt k).
Proof. destruct k; reflexivity. Qed.

Theorem usual_conversion_type a b :
  binarith_type (classify_binarith (intType a) (intType b)) = intType (commonInt a b).
Proof. destruct a, b; reflexivity. Qed.

Theorem promotion_value k z : inRange k z -> convertInt (promoteInt k) z = z.
Proof. intro H. apply convert_preserves. destruct k; cbv [inRange lowerBound promoteInt span zneg] in *; lia. Qed.

Local Lemma small_signed k n z
    (size : 0 < n < Int.zwordsize) (width : span k = two_p n)
    (lo : lowerBound k = -two_p (n-1)) (hi : lowerBound k + span k = two_p (n-1))
    (divides : (span k | Int.modulus)) :
  Int.sign_ext n (Int.repr z) = Int.repr (convertInt k z).
Proof.
  set (i := Int.sign_ext n (Int.repr z)).
  rewrite <- (Int.repr_signed i). f_equal. apply convert_unique.
  - unfold inRange. rewrite hi, lo. apply Int.sign_ext_range; exact size.
  - eapply eqmod_trans; [apply (eqmod_divides Int.modulus); [apply Int.eqm_unsigned_repr|exact divides]|].
    rewrite width. apply eqmod_sym. apply Int.eqmod_sign_ext; exact size.
Qed.

Local Lemma small_unsigned k n z
    (size : 0 <= n < Int.zwordsize) (width : span k = two_p n)
    (lo : lowerBound k = 0) (divides : (span k | Int.modulus)) :
  Int.zero_ext n (Int.repr z) = Int.repr (convertInt k z).
Proof.
  set (i := Int.zero_ext n (Int.repr z)).
  rewrite <- (Int.repr_unsigned i). f_equal. unfold i. rewrite Int.zero_ext_mod by exact size.
  rewrite <- width. apply convert_unique.
  - unfold inRange. rewrite lo, Z.add_0_l. apply Z.mod_pos_bound, span_pos.
  - eapply eqmod_trans; [apply (eqmod_divides Int.modulus); [apply Int.eqm_unsigned_repr|exact divides]|].
    apply eqmod_mod; pose proof (span_pos k); lia.
Qed.

Local Lemma repr_low_long z : Int.repr (Int64.unsigned (Int64.repr z)) = Int.repr z.
Proof.
  apply Int.eqm_samerepr. apply (eqmod_divides Int64.modulus).
  - apply eqmod_sym, Int64.eqm_unsigned_repr.
  - exists 4294967296. reflexivity.
Qed.

Theorem int_cast_value src dst z m (R : inRange src z) :
  sem_cast (intValue src z) (intType src) (intType dst) m = Some (intValue dst (convertInt dst z)).
Proof.
  destruct src, dst; cbv [intType intValue sem_cast classify_cast cast_int_long cast_int_int
      tschar tuchar tshort tushort tint tuint tlong tulong Archi.ptr64 intsize_eq intsize_rec intsize_rect];
    cbv [inRange lowerBound span zneg] in R;
    try rewrite repr_low_long;
    try rewrite Int.signed_repr by (change (-2147483648 <= z <= 2147483647); lia);
    try rewrite Int.unsigned_repr by (change (0 <= z <= 4294967295); lia);
    f_equal; f_equal;
    lazymatch goal with |- _ = _ (convertInt ?k _) =>
    first [apply small_signed | apply small_unsigned
          |apply Int.eqm_samerepr; exact (convert_congruent k z)
          |apply Int64.eqm_samerepr; exact (convert_congruent k z)] end;
    solve [reflexivity | split; vm_compute; congruence
          | apply Z.mod_divide; [discriminate|reflexivity]].
Qed.

(* Read back the mathematical integer through the declared signedness. *)
Definition observeInt k v : option Z :=
  match k, v with
  | (s8 | s16 | s32), Vint i => Some (Int.signed i)
  | (u8 | u16 | u32), Vint i => Some (Int.unsigned i)
  | s64, Vlong i => Some (Int64.signed i) | u64, Vlong i => Some (Int64.unsigned i)
  | _, _ => None
  end.

Theorem observe_repr k z (R : inRange k z) : observeInt k (intValue k z) = Some z.
Proof.
  destruct k; cbv [observeInt intValue]; f_equal; cbv [inRange lowerBound span zneg] in R;
    lazymatch goal with
    | |- Int.signed _ = _ => apply Int.signed_repr; change (-2147483648 <= z <= 2147483647)
    | |- Int.unsigned _ = _ => apply Int.unsigned_repr; change (0 <= z <= 4294967295)
    | |- Int64.signed _ = _ => apply Int64.signed_repr; change (-9223372036854775808 <= z <= 9223372036854775807)
    | |- Int64.unsigned _ = _ => apply Int64.unsigned_repr; change (0 <= z <= 18446744073709551615)
    end; lia.
Qed.

Theorem usual_conversion_values a b x y m (X : inRange a x) (Y : inRange b y) :
  let ty := binarith_type (classify_binarith (intType a) (intType b)) in
  let k := commonInt a b in
  ty = intType k /\
  sem_cast (intValue a x) (intType a) ty m = Some (intValue k (convertInt k x)) /\
  sem_cast (intValue b y) (intType b) ty m = Some (intValue k (convertInt k y)).
Proof. cbv zeta. rewrite usual_conversion_type. split; [reflexivity|]. split; apply int_cast_value; assumption. Qed.

Theorem checkInt_some k z v : checkInt k z = Some v <-> z = v /\ inRange k z.
Proof.
  unfold checkInt, leZ, zadd, inRange.
  destruct (lowerBound k <=? z) eqn:L, (lowerBound k + span k <=? z) eqn:H;
    try apply Z.leb_le in L; try apply Z.leb_gt in L;
    try apply Z.leb_le in H; try apply Z.leb_gt in H; split; intros;
    try discriminate; intuition congruence || lia.
Qed.

(* The same equality test works for both word sizes and either signedness
   once reading a represented integer gives back its mathematical value. *)
Lemma repr_eqb {V : Type} (repr : Z -> V) (read : V -> Z) (eqb : V -> V -> bool)
    (test : forall i j, if eqb i j then i = j else i <> j) x y
    (X : read (repr x) = x) (Y : read (repr y) = y) :
  eqb (repr x) (repr y) = Z.eqb x y.
Proof.
  specialize (test (repr x) (repr y)). destruct (eqb (repr x) (repr y)).
  - symmetry. apply Z.eqb_eq. rewrite <- X, <- Y, test. reflexivity.
  - symmetry. apply Z.eqb_neq. intros ->. contradiction.
Qed.

Lemma promoted_repr k z (P : promoteInt k = k) :
  intValue k z = intValue k (convertInt k z).
Proof.
  destruct k; try discriminate; cbn [intValue]; f_equal;
    lazymatch goal with
    | |- Int.repr _ = Int.repr (convertInt ?t _) =>
      apply Int.eqm_samerepr; exact (convert_congruent t z)
    | |- Int64.repr _ = Int64.repr (convertInt ?t _) =>
      apply Int64.eqm_samerepr; exact (convert_congruent t z)
    end.
Qed.
