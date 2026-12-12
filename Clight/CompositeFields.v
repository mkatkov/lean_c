From Stdlib Require Import List ZArith Lia.
From compcert Require Import Coqlib Maps Errors AST Integers Values Memory Ctypes Cop Ctyping Clight.
From LeanCProof Require Import Execution LocalObjects.
Import ListNotations.
Local Open Scope Z_scope.

Definition aggregateType su id a := match su with Struct => Tstruct id a | Union => Tunion id a end.
Definition memberOffset ce su id ms := match su with
  | Struct => field_offset ce id ms | Union => union_field_offset ce id ms end.

(* Field names must select one real member; unnamed padding cannot be projected. *)
Fixpoint namedMember (id : ident) (ms : members) : option member :=
  match ms with
  | [] => None
  | m :: rest =>
      if ident_eq id (name_member m) then
        if member_is_padding m || existsb (fun n => Pos.eqb id (name_member n)) rest
        then None else Some m
      else namedMember id rest end.

Lemma namedMember_correct id ms m (S : namedMember id ms = Some m) :
    In m ms /\ name_member m = id /\ member_is_padding m = false /\
    field_type id ms = OK (type_member m) /\
    forall n, In n ms -> name_member n = id -> n = m.
Proof.
  induction ms as [|h ms IH]; [discriminate|]. cbn [namedMember] in S; cbn [field_type].
  destruct (ident_eq id (name_member h)) as [E|E].
  - destruct (member_is_padding h || existsb _ ms)%bool eqn:B; [discriminate|].
    injection S as <-. apply Bool.orb_false_iff in B as [P F]. repeat split; auto using in_eq.
    intros n [->|I] H; [reflexivity|]. exfalso.
    assert (T : existsb (fun x => Pos.eqb id (name_member x)) ms = true).
    { apply existsb_exists. exists n. split; [exact I|rewrite H; apply Pos.eqb_refl]. } congruence.
  - destruct (IH S) as [I [K [P [T U]]]]. repeat split; auto using in_cons.
    intros n [<-|J] F; [congruence|auto].
Qed.

Definition carrierBytes ce m bf :=
  match bf with Full => sizeof ce (type_member m) | Bits sz _ _ _ => size_chunk (chunk_for_carrier sz) end.
Definition memberResult a m := change_attributes (Ctyping.attr_add_volatile (attr_volatile a)) (type_member m).

Record FieldLayout := {
  fieldForm : struct_or_union; fieldTag : ident; fieldAttr : attr; fieldComposite : composite;
  selectedMember : member; fieldOffset : Z; fieldSlice : bitfield
}.
Definition fieldType l := memberResult (fieldAttr l) (selectedMember l).
Definition fieldCode base field l := Efield base field (fieldType l).
Definition fieldStorage ce l := carrierBytes ce (selectedMember l) (fieldSlice l).
Definition fieldAlign ce l := layout_alignment ce (type_member (selectedMember l)) (fieldSlice l).

(* Check the whole storage unit. A bit slice can be smaller than the chunk
   that CompCert actually reads or writes. *)
Definition sliceOK bf :=
  match bf with Full => true | Bits sz _ pos width =>
    (0 <=? pos) && (0 <? width) && (pos + width <=? bitsize_intsize sz) end.
Definition fieldBounds ce l :=
  (0 <=? fieldOffset l) && (0 <? fieldStorage ce l) &&
  (fieldOffset l + fieldStorage ce l <=? co_sizeof (fieldComposite l)) &&
  (0 <? fieldAlign ce l) && (fieldOffset l mod fieldAlign ce l =? 0) &&
  (co_alignof (fieldComposite l) mod fieldAlign ce l =? 0) &&
  (co_sizeof (fieldComposite l) <=? Ptrofs.modulus) && sliceOK (fieldSlice l).

Definition resolveMember ce su tag a field co :=
  match namedMember field (co_members co), memberOffset ce su field (co_members co) with
  | Some m, OK (off,bf) =>
      let l := Build_FieldLayout su tag a co m off bf in
      if complete_type ce (type_member m) && fieldBounds ce l then Some l else None
  | _, _ => None end.

Definition resolveComposite (ce : composite_env) su tag a field :=
  match PTree.get tag ce with
  | Some co =>
      match su, co_su co with
      | Struct, Struct | Union, Union => resolveMember ce su tag a field co
      | _, _ => None end
  | None => None end.
Definition resolveField ce parent field :=
  match parent with
  | Tstruct id a => resolveComposite ce Struct id a field
  | Tunion id a => resolveComposite ce Union id a field
  | _ => None end.

Record FieldDeclared (ce : composite_env) parent field l : Prop := {
  field_parent : parent = aggregateType (fieldForm l) (fieldTag l) (fieldAttr l);
  field_registered : PTree.get (fieldTag l) ce = Some (fieldComposite l);
  field_form : co_su (fieldComposite l) = fieldForm l;
  field_named : namedMember field (co_members (fieldComposite l)) = Some (selectedMember l);
  field_offset_rule : memberOffset ce (fieldForm l) field (co_members (fieldComposite l)) =
                         OK (fieldOffset l,fieldSlice l);
  field_complete : complete_type ce (type_member (selectedMember l)) = true;
  field_bounds_checked : fieldBounds ce l = true
}.

Theorem resolveField_complete ce parent field l (D : FieldDeclared ce parent field l) :
    resolveField ce parent field = Some l.
Proof.
  destruct l as [su tag a co m ofs bf].
  destruct D as [Paren C U Name Off T Bounds]. cbn in Paren,C,U,Name,Off,T. subst parent.
  destruct su; cbn [aggregateType resolveField]; unfold resolveComposite; rewrite C,U;
    unfold resolveMember; rewrite Name,Off,T; cbn [andb]; rewrite Bounds; reflexivity.
Qed.

Local Lemma resolveMember_sound ce su tag a field co l (C : PTree.get tag ce = Some co) (F : co_su co = su)
    (D : resolveMember ce su tag a field co = Some l) : FieldDeclared ce (aggregateType su tag a) field l.
Proof.
  unfold resolveMember in D.
  destruct (namedMember field (co_members co)) as [m|] eqn:N; [|discriminate].
  destruct (memberOffset ce su field (co_members co)) as [[off bf]|] eqn:O; [|discriminate].
  destruct (_ && _)%bool eqn:B; [|discriminate]. injection D as <-.
  apply Bool.andb_true_iff in B as [T G]. constructor; assumption || reflexivity.
Qed.

Lemma resolveField_sound ce parent field l (D : resolveField ce parent field = Some l) :
    FieldDeclared ce parent field l.
Proof.
  destruct parent; cbn [resolveField] in D; try discriminate;
    unfold resolveComposite in D; destruct (PTree.get i ce) as [co|] eqn:C; try discriminate;
    destruct (co_su co) eqn:F; try discriminate; exact (resolveMember_sound _ _ _ _ _ _ _ C F D).
Qed.

Lemma member_type_correct ce parent field l (D : FieldDeclared ce parent field l) :
  Ctyping.type_of_member (fieldAttr l) field (co_members (fieldComposite l)) = OK (fieldType l).
Proof.
  unfold Ctyping.type_of_member. destruct (namedMember_correct _ _ _ (field_named _ _ _ _ D)) as [_ [_ [_ [T _]]]].
  now rewrite T.
Qed.

Lemma checked_field_extent ce parent field l (D : FieldDeclared ce parent field l) :
  0 <= fieldOffset l /\ 0 < fieldStorage ce l /\ fieldOffset l + fieldStorage ce l <= co_sizeof (fieldComposite l) /\
  0 < fieldAlign ce l /\ (fieldAlign ce l | fieldOffset l).
Proof.
  pose proof (field_bounds_checked _ _ _ _ D) as B. unfold fieldBounds in B.
  repeat rewrite Bool.andb_true_iff in B. destruct B as [[[[[[[O S] E] A] M] _] _] _].
  apply Z.leb_le in O, E. apply Z.ltb_lt in S,A. apply Z.eqb_eq in M.
  repeat split; try assumption. apply Z.mod_divide; lia.
Qed.

Lemma union_member_zero ce parent field l (D : FieldDeclared ce parent field l) (U : fieldForm l = Union) : fieldOffset l = 0.
Proof.
  pose proof (field_offset_rule _ _ _ _ D) as O. rewrite U in O.
  destruct (namedMember_correct _ _ _ (field_named _ _ _ _ D)) as [_ [_ [_ [T _]]]].
  exact (proj1 (union_field_offset_in_range_gen _ _ _ _ _ _ O T)).
Qed.

Theorem field_location (ge : genv) base field l (D : FieldDeclared ge (typeof base) field l) e le m b ofs
    (B : eval_expr ge e le m base (Vptr b ofs)) :
  forall b' ofs' bf, eval_lvalue ge e le m (fieldCode base field l) b' ofs' bf <->
    b' = b /\ ofs' = Ptrofs.add ofs (Ptrofs.repr (fieldOffset l)) /\ bf = fieldSlice l.
Proof.
  destruct D as [T C F N O P R].
  assert (V : eval_lvalue ge e le m (fieldCode base field l) b (Ptrofs.add ofs (Ptrofs.repr (fieldOffset l))) (fieldSlice l)).
  { unfold fieldCode. destruct (fieldForm l); cbn [aggregateType] in T.
    - eapply eval_Efield_struct; eassumption.
    - eapply eval_Efield_union; eassumption. }
  intros b' ofs' bf. split; [intro E; exact (proj2 (evaluation_unique ge e le m) _ _ _ _ E _ _ _ V)|].
  intros [-> [-> ->]]. exact V.
Qed.

Theorem field_live_range ce parent field l (D : FieldDeclared ce parent field l) m b ofs kind p
    (Fits : Ptrofs.unsigned ofs + co_sizeof (fieldComposite l) <= Ptrofs.modulus)
    (Live : Mem.range_perm m b (Ptrofs.unsigned ofs) (Ptrofs.unsigned ofs + co_sizeof (fieldComposite l)) kind p) :
  let off := Ptrofs.unsigned (Ptrofs.add ofs (Ptrofs.repr (fieldOffset l))) in
  off = Ptrofs.unsigned ofs + fieldOffset l /\ Mem.range_perm m b off (off + fieldStorage ce l) kind p.
Proof.
  destruct (checked_field_extent _ _ _ _ D) as [O [S [R _]]]. cbn zeta.
  pose proof (Ptrofs.unsigned_range ofs) as U. unfold Ptrofs.add.
  rewrite (Ptrofs.unsigned_repr (fieldOffset l)) by (unfold Ptrofs.max_unsigned; lia).
  rewrite Ptrofs.unsigned_repr by (unfold Ptrofs.max_unsigned; lia).
  split; [reflexivity|]. intros z Z. apply Live. lia.
Qed.

Lemma checked_field_layout ce parent field l (D : FieldDeclared ce parent field l) :
    (fieldAlign ce l | co_alignof (fieldComposite l)) /\ co_sizeof (fieldComposite l) <= Ptrofs.modulus /\
    match fieldSlice l with Full => True | Bits sz _ pos width => 0 <= pos /\ 0 < width /\ pos+width <= bitsize_intsize sz end.
Proof.
  pose proof (field_bounds_checked _ _ _ _ D) as B. unfold fieldBounds in B.
  repeat rewrite Bool.andb_true_iff in B. destruct B as [[[[[[[_ _] _] A] _] M] E] S].
  apply Z.ltb_lt in A. apply Z.eqb_eq in M. apply Z.leb_le in E. split; [apply Z.mod_divide; lia|]. split; [exact E|].
  unfold sliceOK in S. destruct (fieldSlice l); [exact I|].
  repeat rewrite Bool.andb_true_iff in S. destruct S as [[P W] H]. apply Z.leb_le in P,H. apply Z.ltb_lt in W. tauto.
Qed.

Theorem field_aligned_at ce parent field l (D : FieldDeclared ce parent field l) base
    (A : (co_alignof (fieldComposite l) | base)) :
    (fieldAlign ce l | base + fieldOffset l).
Proof.
  destruct (checked_field_extent _ _ _ _ D) as [_ [_ [_ [_ O]]]].
  destruct (checked_field_layout _ _ _ _ D) as [P _].
  apply Z.divide_add_r; [eapply Z.divide_trans; eassumption|exact O].
Qed.

Definition fieldBitStart l := layout_start (fieldOffset l) (fieldSlice l).
Definition fieldBitWidth ce l := layout_width ce (type_member (selectedMember l)) (fieldSlice l).

Theorem struct_fields_disjoint ce tag a i j l r (N : i <> j)
    (L : FieldDeclared ce (Tstruct tag a) i l) (R : FieldDeclared ce (Tstruct tag a) j r) :
    fieldBitStart l + fieldBitWidth ce l <= fieldBitStart r \/
    fieldBitStart r + fieldBitWidth ce r <= fieldBitStart l.
Proof.
  assert (P : forall id x, FieldDeclared ce (Tstruct tag a) id x ->
    fieldForm x = Struct /\ fieldTag x = tag).
  { intros id x D. pose proof (field_parent _ _ _ _ D) as T.
    destruct (fieldForm x); inversion T; auto. }
  destruct (P _ _ L) as [SL TL], (P _ _ R) as [SR TR].
  pose proof (field_registered _ _ _ _ L) as CL. pose proof (field_registered _ _ _ _ R) as CR.
  rewrite TL in CL. rewrite TR in CR. assert (C : fieldComposite r = fieldComposite l) by congruence.
  pose proof (field_offset_rule _ _ _ _ L) as OL. pose proof (field_offset_rule _ _ _ _ R) as OR.
  rewrite SL in OL. rewrite SR, C in OR.
  destruct (namedMember_correct _ _ _ (field_named _ _ _ _ L)) as [_ [_ [_ [FL _]]]].
  destruct (namedMember_correct _ _ _ (field_named _ _ _ _ R)) as [_ [_ [_ [FR _]]]]. rewrite C in FR.
  exact (field_offset_no_overlap _ _ _ _ _ _ _ _ _ _ OL FL OR FR N).
Qed.

Theorem field_address_domain (ge : genv) base field l (D : FieldDeclared ge (typeof base) field l)
    e le m b ofs (B : eval_expr ge e le m base (Vptr b ofs)) v :
    eval_expr ge e le m (Eaddrof (fieldCode base field l) (Tpointer (fieldType l) noattr)) v <->
    fieldSlice l = Full /\ v = Vptr b (Ptrofs.add ofs (Ptrofs.repr (fieldOffset l))).
Proof.
  pose proof (field_location _ _ _ _ D _ _ _ _ _ B) as L. split; intro E.
  - inversion E; subst.
    + match goal with H : eval_lvalue _ _ _ _ (fieldCode _ _ _) _ _ _ |- _ =>
        apply L in H as [-> [-> F]] end. auto.
    + match goal with H : eval_lvalue _ _ _ _ (Eaddrof _ _) _ _ _ |- _ => inversion H end.
  - destruct E as [F ->]. constructor. apply L. auto.
Qed.

Theorem local_field_live (ge : genv) vars n id ty field l e0 m e m'
    (D : FieldDeclared ge ty field l) (A : alloc_variables ge e0 m vars e m')
    (N : NoDup (map fst vars)) (I : nth_error vars n = Some (id,ty)) :
    let b := frameBlock (Mem.nextblock m) n in
    let ofs := Ptrofs.repr (fieldOffset l) in
    Ptrofs.unsigned ofs = fieldOffset l /\
    Mem.range_perm m' b (fieldOffset l) (fieldOffset l + fieldStorage ge l) Cur Freeable /\
    forall le b' o bf, eval_lvalue ge e le m' (fieldCode (Evar id ty) field l) b' o bf <->
                      b'=b /\ o=ofs /\ bf=fieldSlice l.
Proof.
  cbn zeta. destruct (local_allocation _ _ _ _ _ _ _ _ _ A N I) as [L [_ P]].
  destruct (checked_field_extent _ _ _ _ D) as [O [S [E _]]].
  destruct (checked_field_layout _ _ _ _ D) as [_ [M _]].
  assert (Size : sizeof ge ty = co_sizeof (fieldComposite l)).
  { rewrite (field_parent _ _ _ _ D). destruct (fieldForm l); cbn [aggregateType sizeof]; now rewrite (field_registered _ _ _ _ D). }
  split; [apply Ptrofs.unsigned_repr; unfold Ptrofs.max_unsigned; lia|]. split.
  - intros z Z. apply P. lia.
  - intro le. assert (B : eval_expr ge e le m' (Evar id ty) (Vptr (frameBlock (Mem.nextblock m) n) Ptrofs.zero)).
    { eapply eval_Elvalue; [apply eval_Evar_local, L|]. apply deref_loc_copy. cbn.
      rewrite (field_parent _ _ _ _ D). destruct (fieldForm l); reflexivity. }
    pose proof (field_location ge (Evar id ty) field l D _ _ _ _ _ B) as F.
    rewrite Ptrofs.add_commut, Ptrofs.add_zero in F. exact F.
Qed.

Definition FieldCodeCorrect (ge : genv) base field (out : FieldLayout * expr) :=
  let '(l,ast) := out in
  FieldDeclared ge (typeof base) field l /\ typeof ast = fieldType l /\
  forall e le m b ofs, eval_expr ge e le m base (Vptr b ofs) ->
    forall b' o bf, eval_lvalue ge e le m ast b' o bf <->
      b' = b /\ o = Ptrofs.add ofs (Ptrofs.repr (fieldOffset l)) /\ bf = fieldSlice l.

Local Definition certifyResolvedField (ge : genv) base field opt (D : resolveField ge (typeof base) field = opt) :
    option { out : FieldLayout * expr | FieldCodeCorrect ge base field out }.
Proof.
  destruct opt as [l|]; [|exact None]. apply Some. exists (l,fieldCode base field l).
  pose proof (resolveField_sound _ _ _ _ D) as F. split; [exact F|]. split; [reflexivity|].
  intros. eapply field_location; eassumption.
Defined.
Definition certifyField (ge : genv) base field := certifyResolvedField ge base field (resolveField ge (typeof base) field) eq_refl.

Theorem certifyField_exact (ge : genv) base field :
    option_map (@proj1_sig _ _) (certifyField ge base field) =
    option_map (fun l => (l,fieldCode base field l)) (resolveField ge (typeof base) field).
Proof.
  assert (P : forall opt (D : resolveField ge (typeof base) field = opt),
    option_map (@proj1_sig _ _) (certifyResolvedField ge base field opt D) =
    option_map (fun l => (l,fieldCode base field l)) opt) by (intros [l|] D; reflexivity).
  apply P.
Qed.

(* Include adjacent bit slices in one carrier and an unnamed zero-width field. *)
Local Definition sampleMembers :=
  [Member_plain 1%positive (Tint I8 Unsigned noattr);
   Member_plain 2%positive (Tint I32 Signed noattr);
   Member_bitfield 3%positive I8 Unsigned noattr 3 false;
   Member_bitfield 4%positive I8 Unsigned noattr 4 false;
   Member_bitfield 5%positive I8 Unsigned noattr 0 true].
Local Definition sampleLookup (parent : type) (id : ident) :=
  match build_composite_env [Composite 1%positive Struct sampleMembers noattr;
                             Composite 2%positive Union sampleMembers noattr] with
  | Error _ => None
  | OK ce => option_map (fun l => (fieldOffset l,fieldSlice l,fieldStorage ce l,fieldType l))
                        (resolveField ce parent id)
  end.

Example sample_struct_offsets :
  let p := Tstruct 1%positive (mk_attr true None) in
  sampleLookup p 2%positive = Some (4,Full,4,Tint I32 Signed (mk_attr true None)) /\
  sampleLookup p 3%positive = Some (8,Bits I8 Unsigned 0 3,1,Tint I8 Signed (mk_attr true None)) /\
  sampleLookup p 4%positive = Some (8,Bits I8 Unsigned 3 4,1,Tint I8 Signed (mk_attr true None)).
Proof. vm_compute; auto. Qed.

Example sample_union_and_rejections :
  sampleLookup (Tunion 2%positive noattr) 4%positive = Some (0,Bits I8 Unsigned 0 4,1,Tint I8 Signed noattr) /\
  sampleLookup (Tstruct 1%positive noattr) 5%positive = None /\
  sampleLookup (Tstruct 1%positive noattr) 6%positive = None /\
  sampleLookup (Tunion 1%positive noattr) 1%positive = None.
Proof. vm_compute; auto. Qed.
