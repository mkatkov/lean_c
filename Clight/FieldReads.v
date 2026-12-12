From Stdlib Require Import ZArith NArith List Lia String.
From compcert Require Import Coqlib Zbits Maps AST Integers Floats Values Memory Events Ctypes Cop Clight ClightBigstep Clightdefs.
From LeanCProof Require Import I32Model IntegerModel IntegerValues IntegerArithmetic IntegerShift FloatModel FloatLiteral
  ScalarExpr ObjectModel StaticLiterals Execution LocalObjects NestedFields AggregateExpr CompositeDeclarations.
Import ListNotations.
Local Open Scope Z_scope.

Local Lemma window_unique s w x y (W : 0 < w)
    (R : windowBase s w <= y < windowBase s w + two_p w) (E : eqmod (two_p w) y x) :
    y = windowValue s w x.
Proof.
  unfold windowValue,zadd,zsub,zmod. rewrite scale_two_p by lia.
  assert (H : eqmod (two_p w) (y - windowBase s w) (x - windowBase s w)).
  { apply eqmod_sub; [exact E|apply eqmod_refl]. }
  rewrite <- (eqmod_mod_eq (two_p w) ltac:(apply two_p_gt_ZERO; lia) _ _ H).
  rewrite Z.mod_small by lia. lia.
Qed.

Local Lemma signed_window w x (W : 0 < w <= Int.zwordsize) :
  Int.sign_ext w x = Int.repr (windowValue true w (Int.unsigned x)).
Proof.
  set (i := Int.sign_ext w x). rewrite <- (Int.repr_signed i). f_equal.
  assert (Base : windowBase true w = - two_p (w - 1)).
  { unfold windowBase, zneg, zsub. now rewrite scale_two_p by lia. }
  destruct (Z.eq_dec w Int.zwordsize) as [->|Lt].
  - unfold i. rewrite Int.sign_ext_above by lia. apply window_unique; [lia| |apply Int.eqm_signed_unsigned].
    rewrite Base. pose proof (Int.signed_range x) as S.
    change (-2147483648 <= Int.signed x <= 2147483647) in S. change (-2147483648 <= Int.signed x < 2147483648). lia.
  - apply window_unique; [lia| |apply Int.eqmod_sign_ext; lia].
    rewrite Base. pose proof (Int.sign_ext_range w x ltac:(lia)).
    replace (two_p w) with (two_p (w-1) * 2).
    + unfold i. lia.
    + change 2 with (two_p 1). rewrite <- two_p_is_exp by lia. f_equal; lia.
Qed.

Local Lemma unsigned_window w x (W : 0 < w <= Int.zwordsize) :
  Int.zero_ext w x = Int.repr (windowValue false w (Int.unsigned x)).
Proof.
  unfold windowValue,windowBase,zadd,zsub,zmod. rewrite Z.sub_0_r,Z.add_0_r,scale_two_p by lia.
  destruct (Z.eq_dec w Int.zwordsize) as [->|Lt].
  - rewrite Int.zero_ext_above by lia. rewrite Z.mod_small by apply Int.unsigned_range.
    symmetry; apply Int.repr_unsigned.
  - rewrite <- (Int.zero_ext_mod w x ltac:(lia)). symmetry; apply Int.repr_unsigned.
Qed.

Local Lemma shifted_carrier raw pos (R : 0 <= raw <= Int.max_unsigned) (P : 0 <= pos < 32) :
  Int.unsigned (Int.shru (Int.repr raw) (Int.repr pos)) = floorDiv raw (shiftScale pos).
Proof.
  rewrite Int.shru_div_two_p, (Int.unsigned_repr raw R), (Int.unsigned_repr pos) by
    (change (0 <= pos <= 4294967295); lia).
  unfold floorDiv. rewrite scale_two_p by lia. apply Int.unsigned_repr.
  pose proof (two_p_gt_ZERO pos ltac:(lia)). split; [apply Z.div_pos; lia|].
  apply Z.le_trans with raw; [apply Z.div_le_upper_bound; nia|lia].
Qed.

Definition scalarDatum k z := match k with scalarInt i => intValue i z | scalarFloat f => floatValue f z end.
Definition scalarChunk k := match k with
  | scalarInt i => integerChunk i | scalarFloat binary32 => Mfloat32 | scalarFloat binary64 => Mfloat64 end.
Definition readChunk r := match r with plainRead k => scalarChunk k
  | sliceRead k _ => match intType k with Tint sz _ _ => chunk_for_carrier sz | _ => Mint64 end end.
Definition carrierDatum r raw := match r with plainRead k => scalarDatum k raw | sliceRead _ _ => Vint (Int.repr raw) end.

Definition ReadLocation r (ty : type) bf pos :=
  ty = scalarType (resultOfRead r) /\
  match r,bf with
  | plainRead _, Full => pos = 0
  | sliceRead k w, Bits sz sg off n =>
      intType k = Tint sz sg noattr /\ pos = off /\ n = Z.of_N w
  | _,_ => False end.

Definition readPosition r ty bf : option Z :=
  if type_eq ty (scalarType (resultOfRead r)) then
    match r,bf with
    | plainRead _, Full => Some 0
    | sliceRead k w, Bits sz sg pos n =>
        if type_eq (intType k) (Tint sz sg noattr) then
          if Z.eq_dec n (Z.of_N w) then Some pos else None else None
    | _,_ => None end
  else None.

Lemma readPosition_exact r ty bf pos : readPosition r ty bf = Some pos <-> ReadLocation r ty bf pos.
Proof.
  unfold readPosition,ReadLocation. destruct (type_eq ty _) as [->|D]; [|intuition congruence].
  destruct r,bf; try (simpl; intuition congruence).
  destruct (type_eq (intType _) _) as [T|T]; [destruct (Z.eq_dec _ _) as [N|N]|]; intuition congruence.
Qed.

Lemma slice_domain k w pos raw z (D : readFieldValue (sliceRead k w) pos raw = Some z) :
  bitWidthOK k w false = true /\ 0 <= pos /\ pos + Z.of_N w <= width k /\
  0 <= raw < span k /\ z = windowValue (lowerBound k <? 0) (Z.of_N w) (raw / shiftScale pos).
Proof.
  cbn [readFieldValue] in D. destruct (sliceInputOK k w pos raw) eqn:B; [|discriminate].
  injection D as <-. unfold sliceInputOK, both, leZ, lessZ, zadd,toZ in B.
  repeat rewrite Bool.andb_true_iff in B. repeat rewrite Z.leb_le in B. rewrite Z.ltb_lt in B. tauto.
Qed.

Local Lemma slice_type k w sz sg (K : intType k = Tint sz sg noattr) :
  intType (bitResultKind k w) =
    Tint sz (if zlt (Z.of_N w) (bitsize_intsize sz) then Signed else sg) noattr.
Proof.
  destruct k; try discriminate; injection K as <- <-; unfold bitResultKind,lessZ,toZ;
    cbn [width bitsize_intsize]; destruct (_ <? _) eqn:B; destruct (zlt _ _);
    try reflexivity; first [apply Z.ltb_lt in B|apply Z.ltb_ge in B]; lia.
Qed.

Local Lemma slice_extract k w sz sg pos raw z (K : intType k = Tint sz sg noattr)
    (D : readFieldValue (sliceRead k w) pos raw = Some z) :
    Vint (bitfield_extract sz sg pos (Z.of_N w) (Int.repr raw)) =
      scalarDatum (resultOfRead (sliceRead k w)) z.
Proof.
  destruct (slice_domain _ _ _ _ _ D) as [Valid [P [Bound [Raw ->]]]].
  assert (Wide : 0 < Z.of_N w <= width k).
  { unfold bitWidthOK,both,either,lessZ,leZ,toZ in Valid. rewrite !Bool.andb_true_iff in Valid.
    cbn in Valid. destruct Valid as [_ [A B]]. apply Z.leb_le in A. apply Z.ltb_lt in B. lia. }
  assert (R : 0 <= raw <= Int.max_unsigned).
  { change (0 <= raw <= 4294967295). destruct k; try discriminate; cbn [span] in Raw; lia. }
  assert (Lim : width k <= 32) by (destruct k; try discriminate; cbn [width]; lia).
  assert (W : 0 < Z.of_N w <= Int.zwordsize) by (change (0 < Z.of_N w <= 32); lia).
  assert (V : forall n, scalarDatum (resultOfRead (sliceRead k w)) n = Vint (Int.repr n)).
  { intro n. unfold resultOfRead,bitResultKind. destruct (lessZ _ _); destruct k; try discriminate; reflexivity. }
  rewrite V. f_equal. unfold bitfield_extract, first_bit.
  change Archi.big_endian with false.
  destruct k; try discriminate; injection K as <- <-;
    match goal with |- context[intsize_eq ?a ?b] => destruct (intsize_eq a b) end; try discriminate;
    match goal with |- context[signedness_eq ?a ?b] => destruct (signedness_eq a b) end; try congruence;
    cbn [proj_sumbool orb]; unfold Int.signed_bitfield_extract, Int.unsigned_bitfield_extract;
    first [rewrite unsigned_window by exact W | rewrite signed_window by exact W];
    rewrite shifted_carrier by lia; reflexivity.
Qed.

Local Lemma window_range s w x (W : 0 < w) :
  let v := windowValue s w x in
  if s then -two_p (w-1) <= v < two_p (w-1) else 0 <= v < two_p w.
Proof.
  unfold windowValue,windowBase,zadd,zsub,zmod,zneg. rewrite (scale_two_p w) by lia.
  assert (Pos : 0 < two_p w) by (pose proof (two_p_gt_ZERO w ltac:(lia)); lia).
  destruct s.
  - rewrite scale_two_p by lia.
    pose proof (Z.mod_pos_bound (x - -two_p (w-1)) (two_p w) Pos).
    assert (E : two_p w = two_p (w-1) * 2).
    { change 2 with (two_p 1). rewrite <- two_p_is_exp by lia. f_equal; lia. }
    cbn zeta. lia.
  - rewrite Z.add_0_r. apply Z.mod_pos_bound,Pos.
Qed.

Local Lemma slice_value_range k w pos raw z (D : readFieldValue (sliceRead k w) pos raw = Some z) :
  inRange (bitResultKind k w) z.
Proof.
  destruct (slice_domain _ _ _ _ _ D) as [V [P [B [R E]]]].
  assert (W : 0 < Z.of_N w).
  { unfold bitWidthOK,both,either in V. rewrite !Bool.andb_true_iff in V.
    destruct V as [_ [_ W]]. now apply Z.ltb_lt in W. }
  pose proof (window_range (lowerBound k <? 0) (Z.of_N w) (raw / shiftScale pos) W) as A.
  rewrite <- E in A. unfold bitResultKind,lessZ,toZ. destruct (Z.of_N w <? width k) eqn:N.
  - apply Z.ltb_lt in N.
    assert (Half : two_p (Z.of_N w - 1) <= two_p (width k - 1)) by (apply two_p_monotone; lia).
    assert (All : two_p (Z.of_N w) <= two_p (width k - 1)) by (apply two_p_monotone; lia).
    destruct k; cbv [lowerBound zneg signedBitKind inRange span width] in *;
      cbn in Half,All,A |- *;
      match type of Half with _ <= ?limit => let n := eval vm_compute in limit in change limit with n in * end; lia.
  - apply Z.ltb_ge in N. assert (Full : Z.of_N w = width k) by lia. rewrite Full in A.
    destruct k; cbv [inRange lowerBound width span zneg] in A |- *; cbn in A |- *;
      repeat match type of A with context[two_power_pos ?p] =>
        let n := eval vm_compute in (two_power_pos p) in change (two_power_pos p) with n in A end; lia.
Qed.

Definition observeDatum k v := match k with scalarInt i => observeInt i v | scalarFloat f => observeFloat f v end.

Theorem read_observation r pos raw z (D : readFieldValue r pos raw = Some z) :
  observeDatum (resultOfRead r) (scalarDatum (resultOfRead r) z) = Some z.
Proof.
  destruct r as [[k|f]|k w].
  - cbn [readFieldValue] in D. destruct (zeroZ pos); [|discriminate].
    apply checkInt_some in D as [-> R]. apply observe_repr,R.
  - cbn [readFieldValue] in D. destruct (zeroZ pos); [|discriminate].
    apply checkInt_some in D as [-> R]. apply float_observe_repr,R.
  - apply observe_repr. eapply slice_value_range,D.
Qed.

Definition initializedCarrier r m b o raw :=
  Mem.load (readChunk r) m b (Ptrofs.unsigned o) = Some (carrierDatum r raw).

Theorem initialized_field_deref r ty bf pos raw z m b o (L : ReadLocation r ty bf pos)
    (D : readFieldValue r pos raw = Some z) (Init : initializedCarrier r m b o raw) :
    deref_loc ty m b o bf (scalarDatum (resultOfRead r) z).
Proof.
  destruct L as [-> L]. destruct r as [k|k w], bf as [|sz sg off n]; try contradiction.
  - subst pos. destruct k as [k|f]; cbn [readFieldValue zeroZ] in D;
      apply checkInt_some in D as [-> Range]; eapply deref_loc_value; try exact Init;
      destruct k || destruct f; reflexivity.
  - destruct L as [K [-> ->]]. pose proof D as Spec.
    destruct (slice_domain _ _ _ _ _ D) as [Valid [P [Bound [Raw _]]]].
    assert (Sizes : width k = bitsize_intsize sz /\ bitsize_intsize sz = bitsize_carrier sz).
    { destruct k; try discriminate; injection K as <- <-; auto. }
    assert (W : 0 < Z.of_N w <= width k).
    { unfold bitWidthOK,both,either,lessZ,leZ,toZ in Valid. rewrite !Bool.andb_true_iff in Valid.
      cbn in Valid. destruct Valid as [_ [A B]]. apply Z.leb_le in A. apply Z.ltb_lt in B. lia. }
    rewrite <- (slice_extract _ _ _ _ _ _ _ K Spec).
    cbn [resultOfRead scalarType]. rewrite (slice_type _ _ _ _ K). apply deref_loc_bitfield.
    apply load_bitfield_intro; try lia; try reflexivity.
    unfold initializedCarrier, readChunk, carrierDatum in Init. rewrite K in Init. exact Init.
Qed.

Local Lemma path_is_field ge base ids out (P : FieldPath ge base ids out) :
    exists parent id ty, nestedCode out = Efield parent id ty.
Proof.
  induction P as [base id l D|base id l next ids rest D F Mode Tail IH];
    [eexists _,_,_; reflexivity|exact IH].
Qed.

(* A location certificate applies to every evaluation in the chosen memory.
   The extra evidence is exactly what ordinary scalar loads inspect there. *)
Theorem initialized_field_read ge base ids out (Path : FieldPath ge base ids out)
    r pos raw z e le m b o (Place : eval_lvalue ge e le m (nestedCode out) b o (nestedSlice out))
    (Shape : ReadLocation r (typeof (nestedCode out)) (nestedSlice out) pos)
    (D : readFieldValue r pos raw = Some z) (Init : initializedCarrier r m b o raw) :
  typeof (nestedCode out) = scalarType (resultOfRead r) /\
  forall v, eval_expr ge e le m (nestedCode out) v <-> v = scalarDatum (resultOfRead r) z.
Proof.
  split; [exact (proj1 Shape)|]. intro v.
  assert (Eval : eval_expr ge e le m (nestedCode out) (scalarDatum (resultOfRead r) z)).
  { eapply eval_Elvalue; [exact Place|]. eapply initialized_field_deref; eassumption. }
  split; [intro V; eapply (proj1 (evaluation_unique ge e le m)); eassumption|intros ->; exact Eval].
Qed.

Local Lemma stored_integer k z (R : inRange k z) :
  Val.load_result (integerChunk k) (intValue k z) = intValue k z.
Proof.
  destruct k; try reflexivity; cbn [integerChunk intValue Val.load_result Val.sign_ext Val.zero_ext]; f_equal.
  all: match type of R with inRange ?k _ =>
    transitivity (Int.repr (convertInt k z)); [|now rewrite convert_preserves] end.
  all: first [apply IntegerValues.small_signed | apply IntegerValues.small_unsigned];
    first [reflexivity | unfold Int.zwordsize,Int.wordsize; cbn; lia | exists 16777216; reflexivity | exists 65536; reflexivity].
Qed.

Lemma stored_carrier r pos raw z (D : readFieldValue r pos raw = Some z) :
  Val.load_result (readChunk r) (carrierDatum r raw) = carrierDatum r raw.
Proof.
  destruct r as [[k|f]|k w].
  - cbn [readFieldValue] in D. destruct (zeroZ pos); [|discriminate].
    apply checkInt_some in D as [_ R]. apply stored_integer, R.
  - destruct f; reflexivity.
  - destruct (slice_domain _ _ _ _ _ D) as [V [_ [_ [R _]]]].
    destruct k; try discriminate; try reflexivity;
      first [exact (stored_integer u8 raw R)|exact (stored_integer u16 raw R)].
Qed.

Theorem initialize_carrier r pos raw z before b o after
    (D : readFieldValue r pos raw = Some z)
    (S : Mem.store (readChunk r) before b (Ptrofs.unsigned o) (carrierDatum r raw) = Some after) :
    initializedCarrier r after b o raw.
Proof. unfold initializedCarrier. rewrite (Mem.load_store_same _ _ _ _ _ _ S), (stored_carrier _ _ _ _ D). reflexivity. Qed.

Theorem carrier_disjoint_store r raw before b o chunk other atByte v after
    (Init : initializedCarrier r before b o raw) (S : Mem.store chunk before other atByte v = Some after)
    (Apart : b <> other \/ Ptrofs.unsigned o + size_chunk (readChunk r) <= atByte \/
      atByte + size_chunk chunk <= Ptrofs.unsigned o) : initializedCarrier r after b o raw.
Proof. unfold initializedCarrier in *. now rewrite (Mem.load_store_other _ _ _ _ _ _ S _ _ _ Apart). Qed.

Theorem carrier_unchanged r raw before after b o (Init : initializedCarrier r before b o raw)
    (Keep : Mem.unchanged_on (fun b' off => b' = b /\ Ptrofs.unsigned o <= off <
       Ptrofs.unsigned o + size_chunk (readChunk r)) before after) : initializedCarrier r after b o raw.
Proof. unfold initializedCarrier in *. eapply Mem.load_unchanged_on; [exact Keep|intros i H; exact (conj eq_refl H)|exact Init]. Qed.

(* Field designations through aggregate locals use their addresses at each
   intermediate step. These designations are stable when the contents change. *)
Lemma path_designates ge base ids out (P : FieldPath ge base ids out) e le m b o
    (B : eval_expr ge e le m base (Vptr b o)) :
    eval_lvalue ge e le m (nestedCode out) b (Ptrofs.add o (Ptrofs.repr (nestedOffset out))) (nestedSlice out).
Proof.
  revert o B. induction P as [base id l D|base id l next ids rest D F Mode Tail IH]; intros o B.
  - apply (proj2 (CompositeFields.field_location _ _ _ _ D _ _ _ _ _ B _ _ _)); auto.
  - set (o' := Ptrofs.add o (Ptrofs.repr (CompositeFields.fieldOffset l))).
    assert (E : eval_expr ge e le m (CompositeFields.fieldCode base id l) (Vptr b o')).
    { eapply eval_Elvalue with (bf := Full); [|now apply deref_loc_copy].
      apply (proj2 (CompositeFields.field_location _ _ _ _ D _ _ _ _ _ B _ _ _)); auto. }
    specialize (IH o' E). unfold o' in IH. rewrite Ptrofs.add_assoc in IH.
    replace (Ptrofs.add (Ptrofs.repr (CompositeFields.fieldOffset l)) (Ptrofs.repr (nestedOffset rest)))
      with (Ptrofs.repr (CompositeFields.fieldOffset l + nestedOffset rest)) in IH; [exact IH|].
    symmetry. unfold Ptrofs.add. apply Ptrofs.eqm_samerepr,Ptrofs.eqm_add; apply Ptrofs.eqm_sym,Ptrofs.eqm_unsigned_repr.
Qed.

Lemma local_field_place ge id ty ids out (P : FieldPath ge (Evar id ty) ids out)
    e le m b (Local : PTree.get id e = Some (b,ty)) :
    eval_lvalue ge e le m (nestedCode out) b (Ptrofs.repr (nestedOffset out)) (nestedSlice out).
Proof.
  destruct (path_parent_layout _ _ _ _ P) as [Mode _].
  assert (B : eval_expr ge e le m (Evar id ty) (Vptr b Ptrofs.zero)).
  { eapply eval_Elvalue; [apply eval_Evar_local, Local|apply deref_loc_copy,Mode]. }
  pose proof (path_designates _ _ _ _ P _ _ _ _ _ B) as L.
  now rewrite Ptrofs.add_commut, Ptrofs.add_zero in L.
Qed.

Local Lemma read_exec entry ge e le m a z
    (Read : forall v, eval_expr ge e le m a v <-> v = z) dst tr temps after result :
  exec_stmt entry ge e le m (Sset dst a) tr temps after result <->
  tr = E0 /\ temps = PTree.set dst z le /\ after = m /\ result = Out_normal.
Proof.
  split.
  - intro E. inversion E; subst. match goal with H : eval_expr _ _ _ _ a _ |- _ => apply Read in H; subst end.
    repeat split.
  - intros [-> [-> [-> ->]]]. constructor. now apply Read.
Qed.

Definition accessSize ge ty bf := match bf with
  | Full => sizeof ge ty | Bits sz _ _ _ => size_chunk (chunk_for_carrier sz) end.

Lemma path_storage_size ge base ids out (P : FieldPath ge base ids out) :
  nestedBytes out = accessSize ge (typeof (nestedCode out)) (nestedSlice out).
Proof.
  induction P as [base id l D|base id l next ids rest D F Mode T IH]; [|exact IH].
  change (CompositeFields.fieldStorage ge l = accessSize ge (CompositeFields.fieldType l) (CompositeFields.fieldSlice l)).
  destruct (CompositeFields.fieldSlice l) eqn:B. apply full_field_storage,B.
  unfold CompositeFields.fieldStorage,CompositeFields.carrierBytes; now rewrite B.
Qed.

Lemma read_storage_size ge base ids out r pos (P : FieldPath ge base ids out)
    (Shape : ReadLocation r (typeof (nestedCode out)) (nestedSlice out) pos) :
  size_chunk (readChunk r) = nestedBytes out.
Proof.
  rewrite (path_storage_size _ _ _ _ P). destruct Shape as [-> S].
  destruct r as [[k|f]|k w], (nestedSlice out); try contradiction.
  - destruct k; reflexivity.
  - destruct f; reflexivity.
  - cbn [readChunk]. now rewrite (proj1 S).
Qed.

(* Writable extent comes from the actual Clight frame allocation. Alignment
   is stated in terms of the memory chunk whose bytes are initialized. *)
Theorem allocated_field_initialization ge id ty ids out (P : FieldPath ge (Evar id ty) ids out)
    r pos raw z (Shape : ReadLocation r (typeof (nestedCode out)) (nestedSlice out) pos)
    (Value : readFieldValue r pos raw = Some z) vars n start before e entered
    (Alloc : alloc_variables ge start before vars e entered) (Names : NoDup (map fst vars))
    (At : nth_error vars n = Some (id,ty)) (Align : (align_chunk (readChunk r) | nestedOffset out)) :
  let b := frameBlock (Mem.nextblock before) n in let o := Ptrofs.repr (nestedOffset out) in
  exists written, Mem.store (readChunk r) entered b (nestedOffset out) (carrierDatum r raw) = Some written /\
    initializedCarrier r written b o raw /\ forall le,
      forall v, eval_expr ge e le written (nestedCode out) v <-> v = scalarDatum (resultOfRead r) z.
Proof.
  cbn zeta. set (b := frameBlock (Mem.nextblock before) n).
  destruct (path_allocated_local _ _ _ _ _ P _ _ _ _ _ _ Alloc Names At) as [O [Range _]].
  destruct (local_allocation _ _ _ _ _ _ _ _ _ Alloc Names At) as [Local _].
  assert (V : Mem.valid_access entered (readChunk r) b (nestedOffset out) Writable).
  { split; [|exact Align]. rewrite (read_storage_size _ _ _ _ _ _ P Shape).
    eapply Mem.range_perm_implies; [exact Range|constructor]. }
  destruct (Mem.valid_access_store _ _ _ _ (carrierDatum r raw) V) as [written Write].
  exists written. split; [exact Write|].
  assert (Init : initializedCarrier r written b (Ptrofs.repr (nestedOffset out)) raw).
  { eapply initialize_carrier; [exact Value|rewrite O; exact Write]. }
  split; [exact Init|]. intro le. eapply (proj2 (initialized_field_read _ _ _ _ P r pos raw z _ le written b _
    (local_field_place _ _ _ _ _ P _ _ _ _ Local) Shape Value Init)).
Qed.

Lemma scalar_access k : access_mode (scalarType k) = By_value (scalarChunk k).
Proof. destruct k as [[]|[]]; reflexivity. Qed.

Local Lemma deref_needs_load r ty bf pos m b o v (Shape : ReadLocation r ty bf pos)
    (E : deref_loc ty m b o bf v) : exists x, Mem.load (readChunk r) m b (Ptrofs.unsigned o) = Some x.
Proof.
  destruct Shape as [T L]. destruct r as [k|k w],bf; try contradiction.
  - subst ty. inversion E; subst; rewrite scalar_access in *; try discriminate.
    match goal with H : By_value _ = By_value _ |- _ => injection H as <- end. eauto.
  - destruct L as [K _]. inversion E; subst.
    match goal with H : load_bitfield _ _ _ _ _ _ _ _ |- _ => inversion H; subst end.
    cbn [readChunk]. rewrite K. eauto.
Qed.

Theorem local_field_after_free ge id ty ids out (P : FieldPath ge (Evar id ty) ids out)
    r pos e le before b lo hi after (Local : PTree.get id e = Some (b,ty))
    (Shape : ReadLocation r (typeof (nestedCode out)) (nestedSlice out) pos)
    (Free : Mem.free before b lo hi = Some after)
    (Overlap : exists i, lo <= i < hi /\ Ptrofs.unsigned (Ptrofs.repr (nestedOffset out)) <= i <
      Ptrofs.unsigned (Ptrofs.repr (nestedOffset out)) + size_chunk (readChunk r)) :
    forall v, ~ eval_expr ge e le after (nestedCode out) v.
Proof.
  intros v Eval. pose proof (local_field_place _ _ _ _ _ P e le after b Local) as Place.
  destruct (path_is_field _ _ _ _ P) as [parent [field [t Code]]].
  rewrite Code in Eval,Place,Shape. inversion Eval; subst.
  match goal with H : eval_lvalue _ _ _ _ (Efield _ _ _) _ _ _ |- _ =>
    destruct (proj2 (evaluation_unique ge e le after) _ _ _ _ H _ _ _ Place) as [-> [-> ->]]
  end.
  match goal with H : deref_loc _ after _ _ _ _ |- _ =>
    destruct (deref_needs_load _ _ _ _ _ _ _ _ Shape H) as [x Read]
  end.
  destruct (Mem.load_valid_access _ _ _ _ _ Read) as [Perm _].
  destruct Overlap as [i [F R]]. exact (Mem.perm_free_2 _ _ _ _ _ Free i Cur Readable F (Perm i R)).
Qed.

Record FieldAccess := fieldAccess { place : NestedLocation; interpretation : FieldRead; bitPosition : Z }.
Definition decodeReadMember word := bind1 fieldReadOf (decodeMemberPair word).
Definition readAligned r out := (nestedOffset out mod align_chunk (readChunk r) =? 0).
Lemma readAligned_exact r out : readAligned r out = true <-> (align_chunk (readChunk r) | nestedOffset out).
Proof.
  unfold readAligned. rewrite Z.eqb_eq. apply Z.mod_divide. pose proof (align_chunk_pos (readChunk r)); lia.
Qed.
Definition fieldAccessCode ge root vol localWord path result member :=
  match selectionCode ge root vol localWord path result, decodeReadMember member with
  | Some out, Some r => if readAligned r out then
      option_map (fieldAccess out r) (readPosition r (typeof (nestedCode out)) (nestedSlice out)) else None
  | _, _ => None end.

Definition LocalReadBehavior ge base out r pos :=
  forall id ty e le m b (Base : base = Evar id ty) (Local : PTree.get id e = Some (b,ty)) raw z,
  readFieldValue r pos raw = Some z ->
  initializedCarrier r m b (Ptrofs.repr (nestedOffset out)) raw ->
  let v := scalarDatum (resultOfRead r) z in
  (forall x, eval_expr ge e le m (nestedCode out) x <-> x=v) /\
  forall entry dst tr temps after result, exec_stmt entry ge e le m (Sset dst (nestedCode out)) tr temps after result <->
    tr=E0 /\ temps=PTree.set dst v le /\ after=m /\ result=Out_normal.

Record FieldReadCorrect (prog : Clight.program) rows root vol localWord path result member a : Prop := {
  read_selection : SelectionCertificate prog rows root vol localWord path result (place a);
  read_member : decodeReadMember member = Some (interpretation a);
  read_location : ReadLocation (interpretation a) (typeof (nestedCode (place a))) (nestedSlice (place a)) (bitPosition a);
  read_alignment : (align_chunk (readChunk (interpretation a)) | nestedOffset (place a));
  read_behavior : forall input, readSelection root vol localWord path result = Some input ->
    LocalReadBehavior (globalenv prog) (selectionBase input) (place a) (interpretation a) (bitPosition a)
}.

Theorem fieldAccess_correct prog rows root vol localWord path result member a
    (Defs : nativeDefinitions rows = Some (prog_types prog)) (Included : In root rows)
    (C : fieldAccessCode (globalenv prog) root vol localWord path result member = Some a) :
    FieldReadCorrect prog rows root vol localWord path result member a.
Proof.
  unfold fieldAccessCode in C. destruct (selectionCode _ _ _ _ _ _) as [out|] eqn:S; [|discriminate].
  destruct (decodeReadMember _) as [r|] eqn:M; [|discriminate].
  destruct (readAligned r out) eqn:Al; [apply readAligned_exact in Al|discriminate].
  destruct (readPosition _ _ _) as [pos|] eqn:L; [|discriminate]. injection C as <-.
  apply selectionCode_exact in S as [input [I Correct]]. destruct Correct as [P T]. apply readPosition_exact in L.
  constructor; cbn; [|exact M|exact L|exact Al|].
  - split; [exact (conj Defs (prog_comp_env_eq prog))|]. split; [exact Included|]. exists input; auto.
    split; [exact I|exact (conj P T)].
  - intros x E. rewrite I in E; injection E as <-.
    intros id ty e le m b Base Local raw z Val Init. rewrite Base in P.
    pose proof (local_field_place _ _ _ _ _ P e le m b Local) as Address.
    pose proof (proj2 (initialized_field_read _ _ _ _ P _ _ _ _ _ _ _ _ _ Address L Val Init)) as R.
    split; [exact R|intros; now apply read_exec].
Qed.

Local Definition certifyAccessCode prog rows root vol localWord path result member D I opt
    (E : fieldAccessCode (globalenv prog) root vol localWord path result member = opt) :
    option {a | FieldReadCorrect prog rows root vol localWord path result member a} :=
  match opt as found return fieldAccessCode (globalenv prog) root vol localWord path result member = found -> _ with
  | Some a => fun H => Some (exist _ a (fieldAccess_correct _ _ _ _ _ _ _ _ _ D I H))
  | None => fun _ => None end E.
Definition certifyFieldRead prog rows root D I vol localWord path result member :=
  certifyAccessCode prog rows root vol localWord path result member D I
    (fieldAccessCode (globalenv prog) root vol localWord path result member) eq_refl.

Theorem certifyFieldRead_exact prog rows root D I vol localWord path result member :
  option_map (@proj1_sig _ _) (certifyFieldRead prog rows root D I vol localWord path result member) =
    fieldAccessCode (globalenv prog) root vol localWord path result member.
Proof.
  unfold certifyFieldRead. generalize (eq_refl (fieldAccessCode (globalenv prog) root vol localWord path result member)).
  generalize (fieldAccessCode (globalenv prog) root vol localWord path result member) at 2 3 4.
  intros [a|] H; reflexivity.
Qed.

(* Coverage is stated using the target path and declaration judgments. *)
Theorem field_read_admitted prog rows root D I vol localWord path result member input out r pos
    (Args : readSelection root vol localWord path result = Some input)
    (Path : SelectionCorrect (globalenv prog) input out)
    (Word : decodeReadMember member = Some r)
    (L : ReadLocation r (typeof (nestedCode out)) (nestedSlice out) pos)
    (Align : (align_chunk (readChunk r) | nestedOffset out)) :
    exists proof, certifyFieldRead prog rows root D I vol localWord path result member =
      Some (exist _ (fieldAccess out r pos) proof).
Proof.
  assert (S : selectionCode (globalenv prog) root vol localWord path result = Some out).
  { apply selectionCode_exact; eauto. }
  pose proof (certifyFieldRead_exact prog rows root D I vol localWord path result member) as C.
  unfold fieldAccessCode in C. rewrite S,Word,(proj2 (readAligned_exact _ _) Align),(proj2 (readPosition_exact _ _ _ _) L) in C.
  destruct (certifyFieldRead _ _ _ _ _ _ _ _ _ _) as [[actual proof]|]; [|discriminate].
  cbn in C. injection C as ->. eauto.
Qed.

Definition AdmissibleReadInput r pos raw :=
  match r with
  | plainRead (scalarInt k) => pos=0 /\ inRange k raw
  | plainRead (scalarFloat f) => pos=0 /\ inRange (floatBitsKind f) raw
  | sliceRead k w => width k <= 32 /\ 0 < Z.of_N w /\ 0 <= pos /\
      pos + Z.of_N w <= width k /\ 0 <= raw < span k
  end.

Theorem read_input_exact r pos raw :
    (exists z, readFieldValue r pos raw = Some z) <-> AdmissibleReadInput r pos raw.
Proof.
  destruct r as [[k|f]|k w]; cbn [AdmissibleReadInput readFieldValue].
  1,2: unfold zeroZ; destruct (pos =? 0) eqn:Z;
    [apply Z.eqb_eq in Z; subst; split; [intros [z H]; apply checkInt_some in H; tauto|intros [_ R]; exists raw; apply checkInt_some; auto]
    |apply Z.eqb_neq in Z; split; [intros [? H]; discriminate|tauto]].
  assert (C : bitCarrierOK k = true <-> width k <= 32) by (destruct k; cbn [width bitCarrierOK]; intuition congruence || lia).
  assert (V : sliceInputOK k w pos raw = true <->
      width k <= 32 /\ 0 < Z.of_N w /\ 0 <= pos /\ pos + Z.of_N w <= width k /\ 0 <= raw < span k).
  { unfold sliceInputOK,bitWidthOK,leZ,lessZ,both,either,toZ,zadd. cbn [orb].
    repeat rewrite Bool.andb_true_iff. rewrite C. repeat rewrite Z.leb_le. repeat rewrite Z.ltb_lt. lia. }
  destruct (sliceInputOK k w pos raw) eqn:B.
  - split; [intro; now apply V|intros; eauto].
  - split; [intros [? H]; discriminate|intro H; apply V in H; discriminate].
Qed.

(* For an accepted artifact, alignment is discharged when the code is built.
   The caller supplies an allocated matching frame and an admissible input. *)
Theorem certified_read_initializable prog rows root vol localWord path result member a
    (Cert : FieldReadCorrect prog rows root vol localWord path result member a)
    input (Args : readSelection root vol localWord path result = Some input) id ty
    (Base : selectionBase input = Evar id ty) vars n start before e entered
    (Alloc : alloc_variables (globalenv prog) start before vars e entered)
    (Names : NoDup (map fst vars)) (At : nth_error vars n = Some (id,ty)) raw
    (Admitted : AdmissibleReadInput (interpretation a) (bitPosition a) raw) :
  let r := interpretation a in let location := place a in let b := frameBlock (Mem.nextblock before) n in
  exists z written, readFieldValue r (bitPosition a) raw = Some z /\
    Mem.store (readChunk r) entered b (nestedOffset location) (carrierDatum r raw) = Some written /\
    forall le v, eval_expr (globalenv prog) e le written (nestedCode location) v <-> v = scalarDatum (resultOfRead r) z.
Proof.
  cbn zeta. destruct Cert as [[_ [_ [x [Input [P _]]]]] Word Shape Alignment Run].
  rewrite Args in Input; injection Input as <-. rewrite Base in P.
  destruct (proj2 (read_input_exact _ _ _) Admitted) as [z D].
  destruct (allocated_field_initialization _ _ _ _ _ P _ _ _ _ Shape D _ _ _ _ _ _ Alloc Names At Alignment)
    as [written [Store [_ Read]]]. exists z,written. auto.
Qed.

Local Open Scope string_scope.
Local Definition sharedByteDefs := match nativeDefinitions fieldReadExample with Some ds => ds | None => [] end.
Local Definition sharedByteProg : Clight.program := mkprogram sharedByteDefs [] [] 1%positive I.
Local Definition sharedByteRoot := hd (declarationWord false "" []) fieldReadExample.
Local Lemma pair_registered : nativeDefinitions fieldReadExample = Some (prog_types sharedByteProg).
Proof. reflexivity. Qed.
Local Lemma pair_root_in : In sharedByteRoot fieldReadExample.
Proof. left; reflexivity. Qed.
Local Definition byteAccess (signed : bool) :=
  let base := localAggregateBase false 0 false 0 in
  let id := if signed then 2%positive else 1%positive in
  let sg := if signed then Signed else Unsigned in let pos := if signed then 3 else 0 in
  fieldAccess (Build_NestedLocation (Efield base id (intType s8)) 0 (Bits I8 sg pos 3) 1)
    (sliceRead (if signed then s8 else u8) 3) pos.

Local Definition bytePath (signed : bool) := if signed then ["1Q"] else ["Q"].
Local Definition byteMember (signed : bool) := (if signed then "B0" else "B1","11Q").
Example shared_byte_certificate signed :
  option_map (@proj1_sig _ _) (certifyFieldRead sharedByteProg fieldReadExample sharedByteRoot
    pair_registered pair_root_in false "Q" (bytePath signed) ("F0","") (byteMember signed)) = Some (byteAccess signed).
Proof. rewrite certifyFieldRead_exact. destruct signed; reflexivity. Qed.

Example shared_byte_reads signed e le before b after
    (Local : PTree.get 1%positive e = Some (b,schemaType false 0 false))
    (Write : Mem.store Mint8unsigned before b 0 (Vint (Int.repr 63)) = Some after) :
    forall v, eval_expr (globalenv sharedByteProg) e le after (nestedCode (place (byteAccess signed))) v <->
      v = Vint (Int.repr (if signed then -1 else 7)).
Proof.
  pose proof (shared_byte_certificate signed) as C. rewrite certifyFieldRead_exact in C.
  pose proof (fieldAccess_correct _ _ _ _ _ _ _ _ _ pair_registered pair_root_in C) as Cert.
  set (input := selectionInput (localAggregateBase false 0 false 0)
    [if signed then 2%positive else 1%positive] (intType s8)).
  assert (Args : readSelection sharedByteRoot false "Q" (bytePath signed) ("F0","") = Some input)
    by (destruct signed; reflexivity).
  set (a := byteAccess signed).
  assert (D : readFieldValue (interpretation a) (bitPosition a) 63 = Some (if signed then -1 else 7))
    by (destruct signed; reflexivity).
  assert (Init : initializedCarrier (interpretation a) after b (Ptrofs.repr (nestedOffset (place a))) 63).
  { eapply initialize_carrier; [exact D|]. destruct signed; exact Write. }
  pose proof (read_behavior _ _ _ _ _ _ _ _ _ Cert _ Args 1%positive (schemaType false 0 false)
    e le after b eq_refl Local 63 _ D Init) as [Read _].
  destruct signed; exact Read.
Qed.
