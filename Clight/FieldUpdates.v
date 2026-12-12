From Stdlib Require Import List ZArith NArith Lia.
From compcert Require Import Coqlib Maps Integers Values Memory Events Ctypes Cop Clight ClightBigstep.
From LeanCProof Require Import I32Model IntegerModel IntegerValues FloatModel ObjectModel Execution NestedFields FieldReads.
Local Open Scope Z_scope.

Local Lemma carrier_limit sz : bitsize_carrier sz <= Int.zwordsize.
Proof. destruct sz; compute; congruence. Qed.

Local Lemma extract_local sz sg pos w x y
    (P : 0 <= pos) (W : 0 < w) (End : pos + w <= bitsize_carrier sz)
    (Same : forall j, pos <= j < pos + w -> Int.testbit x j = Int.testbit y j) :
  bitfield_extract sz sg pos w x = bitfield_extract sz sg pos w y.
Proof.
  unfold bitfield_extract,first_bit. change Archi.big_endian with false.
  pose proof (carrier_limit sz). destruct (_ || _)%bool; apply Int.same_bits_eq; intros i I.
  - rewrite !Int.bits_unsigned_bitfield_extract by lia. destruct (zlt i w); [apply Same; lia|reflexivity].
  - rewrite !Int.bits_signed_bitfield_extract by lia. apply Same. destruct (zlt i w); lia.
Qed.

Local Lemma extract_insert sz sg pos w c x (P : 0 <= pos) (W : 0 < w) (End : pos + w <= bitsize_carrier sz) :
  bitfield_extract sz sg pos w (Int.bitfield_insert (first_bit sz pos w) w c x) = bitfield_normalize sz sg w x.
Proof.
  unfold bitfield_extract,first_bit,bitfield_normalize. change Archi.big_endian with false.
  pose proof (carrier_limit sz). destruct (_ || _)%bool; apply Int.same_bits_eq; intros i I.
  - rewrite Int.bits_unsigned_bitfield_extract, Int.bits_zero_ext by lia.
    destruct (zlt i w); [|reflexivity]. rewrite Int.bits_bitfield_insert by lia.
    unfold proj_sumbool. rewrite zle_true,zlt_true by lia. replace (i+pos-pos) with i by lia. reflexivity.
  - rewrite Int.bits_signed_bitfield_extract,Int.bits_sign_ext by lia.
    destruct (zlt i w); rewrite Int.bits_bitfield_insert by lia;
      unfold proj_sumbool; rewrite zle_true,zlt_true by lia; cbn [andb proj_sumbool];
      f_equal; lia.
Qed.

(* Loading a stored I8/I16 carrier can discard higher register bits. All
   bits in the memory chunk retain the values used in the actual write. *)
Local Lemma reload_carrier sz before b o x after
    (S : Mem.storev (chunk_for_carrier sz) before (Vptr b o) (Vint x) = Some after) :
  exists c, Mem.loadv (chunk_for_carrier sz) after (Vptr b o) = Some (Vint c) /\
    forall j, 0 <= j < bitsize_carrier sz -> Int.testbit c j = Int.testbit x j.
Proof.
  cbn [Mem.storev] in S. cbn [Mem.loadv]. rewrite (Mem.load_store_same _ _ _ _ _ _ S).
  destruct sz; cbn [chunk_for_carrier Val.load_result Val.zero_ext bitsize_carrier];
    eexists; split; try reflexivity.
  all: intros j B; rewrite Int.bits_zero_ext,zlt_true by lia; reflexivity.
Qed.

Theorem assigned_bitfield_reads_back ty sz sg pos w before b o x after v
    (A : store_bitfield ty sz sg pos w before (Vptr b o) x after v) :
    load_bitfield ty sz sg pos w after (Vptr b o) v.
Proof.
  inversion A as [sz' resultTy attr sg' pos' w' m addr old new m' P W End Ty Prev Store]; subst.
  destruct (reload_carrier _ _ _ _ _ _ Store) as [c [Read Bits]].
  replace (bitfield_normalize sz sg w new) with (bitfield_extract sz sg pos w c).
  - econstructor; eauto.
  - rewrite <- (extract_insert sz sg pos w old new) by lia. apply extract_local; auto; try lia.
    intros; apply Bits; lia.
Qed.

Theorem adjacent_bitfield_kept ty sz sg pos w before b o x after assigned
    otherTy otherSg otherPos otherWidth observed
    (A : store_bitfield ty sz sg pos w before (Vptr b o) x after assigned)
    (Old : load_bitfield otherTy sz otherSg otherPos otherWidth before (Vptr b o) observed)
    (Apart : pos + w <= otherPos \/ otherPos + otherWidth <= pos) :
    load_bitfield otherTy sz otherSg otherPos otherWidth after (Vptr b o) observed.
Proof.
  inversion A as [sz' resultTy attr sg' pos' w' m addr old new m' P W End Ty Prev Store]; subst.
  inversion Old as [sz' res attr' sg' pos' w' m addr prev Q Wide Limit RT ReadBefore]; subst.
  assert (prev = old) by congruence. subst prev. pose proof (carrier_limit sz).
  destruct (reload_carrier _ _ _ _ _ _ Store) as [c [Read Bits]].
  replace (bitfield_extract sz otherSg otherPos otherWidth old) with (bitfield_extract sz otherSg otherPos otherWidth c).
  - econstructor; eauto.
  - apply extract_local; try lia. intros j J. rewrite Bits by lia.
    unfold first_bit. change Archi.big_endian with false. rewrite Int.bits_bitfield_insert by lia.
    destruct (zle pos j), (zlt j (pos+w)); cbn [andb proj_sumbool]; reflexivity || lia.
Qed.

(* assign_loc forgets the normalized assignment result. A later read of the
   exact selected expression recovers it from memory, including sign extension. *)
Theorem assigned_local_bitfield ge id ty ids out (P : FieldPath ge (Evar id ty) ids out)
    e le m b after sz sg pos w n (Local : PTree.get id e = Some (b,ty))
    (Slice : nestedSlice out = Bits sz sg pos w)
    (Write : assign_loc ge (typeof (nestedCode out)) m b (Ptrofs.repr (nestedOffset out))
      (nestedSlice out) (Vint n) after) :
  forall v, eval_expr ge e le after (nestedCode out) v <-> v = Vint (bitfield_normalize sz sg w n).
Proof.
  rewrite Slice in Write. inversion Write; subst.
  match goal with H : store_bitfield _ _ _ _ _ _ _ _ _ _ |- _ =>
    pose proof (assigned_bitfield_reads_back _ _ _ _ _ _ _ _ _ _ _ H) as Read; inversion H; subst
  end.
  assert (Eval : eval_expr ge e le after (nestedCode out) (Vint (bitfield_normalize sz sg w n))).
  { eapply eval_Elvalue; [exact (local_field_place _ _ _ _ _ P e le after b Local)|].
    rewrite Slice. apply deref_loc_bitfield,Read. }
  intro v. split; [intro V; eapply (proj1 (evaluation_unique ge e le after)); eassumption|intros ->; exact Eval].
Qed.

Local Lemma writable_bitfield_assignment ty sz sg pos w m b o z
    (Read : load_bitfield ty sz sg pos w m (Vptr b o) z)
    (Writable : Mem.valid_access m (chunk_for_carrier sz) b (Ptrofs.unsigned o) Writable) n :
  exists after, store_bitfield ty sz sg pos w m (Vptr b o) (Vint n) after (Vint (bitfield_normalize sz sg w n)).
Proof.
  inversion Read as [sz' res attr sg' pos' w' m' a c P W End Ty Load]; subst.
  destruct (Mem.valid_access_store _ _ _ _ (Vint (Int.bitfield_insert (first_bit sz pos w) w c n)) Writable)
    as [after S]. exists after. econstructor; eauto.
Qed.

Local Lemma assigned_number k w sz sg n
    (K : intType k = Tint sz sg noattr) (Width : 0 < Z.of_N w <= bitsize_intsize sz) :
  Vint (bitfield_normalize sz sg (Z.of_N w) n) = scalarDatum (resultOfRead (sliceRead k w))
    (windowValue (lowerBound k <? 0) (Z.of_N w) (Int.unsigned n)).
Proof.
  assert (V : forall z, scalarDatum (resultOfRead (sliceRead k w)) z = Vint (Int.repr z)).
  { intro z. unfold resultOfRead, bitResultKind. destruct (lessZ _ _); destruct k; try discriminate; reflexivity. }
  rewrite V. f_equal. unfold bitfield_normalize. destruct k; try discriminate; injection K as <- <-;
    match goal with |- context[intsize_eq ?a ?b] => destruct (intsize_eq a b) end; try discriminate;
    match goal with |- context[signedness_eq ?a ?b] => destruct (signedness_eq a b) end; try congruence;
    cbn [proj_sumbool orb]; first [apply FieldReads.unsigned_window|apply FieldReads.signed_window];
    change (0 < Z.of_N w <= 32); cbn [bitsize_intsize] in Width; lia.
Qed.

Local Lemma assignment_outcomes entry ge e le before a rhs b o bf rhsVal n after
    (L : eval_lvalue ge e le before a b o bf) (R : eval_expr ge e le before rhs rhsVal)
    (C : sem_cast rhsVal (typeof rhs) (typeof a) before = Some n)
    (A : assign_loc ge (typeof a) before b o bf n after) tr temps m outcome :
    exec_stmt entry ge e le before (Sassign a rhs) tr temps m outcome <->
      tr=E0 /\ temps=le /\ m=after /\ outcome=Out_normal.
Proof.
  split; [intro E|intros [-> [-> [-> ->]]]; econstructor; eassumption].
  inversion E; subst. match goal with H : eval_lvalue _ _ _ _ a _ _ _ |- _ =>
    destruct (proj2 (evaluation_unique ge e _ before) _ _ _ _ H _ _ _ L) as [B [O F]]; subst end.
  match goal with H : eval_expr _ _ _ _ rhs _ |- _ =>
    pose proof (proj1 (evaluation_unique ge e _ before) _ _ H _ R) as Eq; subst end.
  repeat split. eapply assign_unique; [|exact A]. congruence.
Qed.

(* The assignment performs the real Clight read-modify-write through the
   selected lvalue. The conversion of the caller's RHS supplies the n stored
   by assign_loc. Its result may be narrowed again to the field width. *)
Theorem local_bitfield_assignment entry ge id ty ids out (P : FieldPath ge (Evar id ty) ids out)
    k w pos raw old e le before b rhs rhsVal n sz sg
    (Local : PTree.get id e = Some (b,ty))
    (Shape : ReadLocation (sliceRead k w) (typeof (nestedCode out)) (nestedSlice out) pos)
    (Slice : nestedSlice out = Bits sz sg pos (Z.of_N w))
    (Defined : readFieldValue (sliceRead k w) pos raw = Some old)
    (Init : initializedCarrier (sliceRead k w) before b (Ptrofs.repr (nestedOffset out)) raw)
    (Writable : Mem.valid_access before (chunk_for_carrier sz) b (Ptrofs.unsigned (Ptrofs.repr (nestedOffset out))) Writable)
    (Rhs : eval_expr ge e le before rhs rhsVal)
    (Cast : sem_cast rhsVal (typeof rhs) (typeof (nestedCode out)) before = Some (Vint n)) :
  let z := windowValue (lowerBound k <? 0) (Z.of_N w) (Int.unsigned n) in
  exists after, (forall tr temps m result, exec_stmt entry ge e le before (Sassign (nestedCode out) rhs) tr temps m result <->
      tr=E0 /\ temps=le /\ m=after /\ result=Out_normal) /\
    forall dst tr temps final result, exec_stmt entry ge e le after (Sset dst (nestedCode out)) tr temps final result <->
      tr=E0 /\ temps=PTree.set dst (scalarDatum (resultOfRead (sliceRead k w)) z) le /\ final=after /\ result=Out_normal.
Proof.
  cbn zeta. pose proof (initialized_field_deref _ _ _ _ _ _ _ _ _ Shape Defined Init) as Prior.
  rewrite Slice in Prior. inversion Prior; subst.
  match goal with H : load_bitfield _ _ _ _ _ _ _ _ |- _ =>
    destruct (writable_bitfield_assignment _ _ _ _ _ _ _ _ _ H Writable n) as [after Store] end.
  assert (A : assign_loc ge (typeof (nestedCode out)) before b (Ptrofs.repr (nestedOffset out))
    (nestedSlice out) (Vint n) after).
  { rewrite Slice. eapply assign_loc_bitfield; exact Store. }
  exists after. split.
  - intros. eapply assignment_outcomes; [eapply local_field_place; eassumption|exact Rhs|exact Cast|exact A].
  - pose proof (assigned_local_bitfield _ _ _ _ _ P _ le _ _ _ _ _ _ _ _ Local Slice A) as Value.
    rewrite Slice in Shape. destruct Shape as [_ [K _]].
    assert (W : 0 < Z.of_N w <= bitsize_intsize sz) by (inversion Store; subst; assumption).
    rewrite (assigned_number k w sz sg n K W) in Value. intros. now apply FieldReads.read_exec.
Qed.
