From Stdlib Require Import List ZArith NArith Lia String.
From compcert Require Import Coqlib Maps Errors AST Integers Values Memory Ctypes Ctyping Clight.
From LeanCProof Require Import I32Model IntegerModel FloatModel ScalarExpr ObjectModel LocalObjects ObjectExpr CompositeFields.
Import ListNotations.
Local Open Scope Z_scope.

Definition aggregateForm (isUnion : bool) := if isUnion then Union else Struct.
Definition qualification vol := mk_attr vol None.
Definition qualifiedScalar k vol := change_attributes (fun _ => qualification vol) (scalarType k).
Definition scalarMember id d := Member_plain id (qualifiedScalar (memberKind d) (memberVolatile d)).
Fixpoint schemaMembers (start : nat) (ds : list PlainMember) :=
  match ds with
  | [] => [] | d :: rest => scalarMember (frameId start) d :: schemaMembers (S start) rest end.
Definition schemaDefinition isUnion tag ds := Composite (N.succ_pos tag) (aggregateForm isUnion) (schemaMembers O ds) noattr.
Definition schemaType isUnion tag vol := aggregateType (aggregateForm isUnion) (N.succ_pos tag) (qualification vol).

Local Lemma qualified_scalar_layout ce d :
  let ty := qualifiedScalar (memberKind d) (memberVolatile d) in
  sizeof ce ty = memberBytes d /\ alignof ce ty = memberBytes d /\ complete_type ce ty = true.
Proof. destruct d as [[[]|[]] v]; repeat split; reflexivity. Qed.

Local Lemma member_result_type id d vol :
  memberResult (qualification vol) (scalarMember id d) =
  qualifiedScalar (memberKind d) (either (memberVolatile d) vol).
Proof. destruct d as [[[]|[]] v]; reflexivity. Qed.

Local Lemma plain_next ce pos id d :
  next_field ce pos (scalarMember id d) = afterPlainMember pos d.
Proof.
  cbn [next_field scalarMember]. unfold bitalignof, bitsizeof, afterPlainMember, memberBits.
  destruct (qualified_scalar_layout ce d) as [S [A _]]. rewrite S, A. reflexivity.
Qed.
Local Lemma plain_layout ce pos id d :
  layout_field ce pos (scalarMember id d) = OK (floorDiv (alignUp pos (memberBits d)) 8, Full).
Proof.
  cbn [layout_field scalarMember]. unfold bitalignof, memberBits.
  rewrite (proj1 (proj2 (qualified_scalar_layout ce d))). reflexivity.
Qed.

Local Lemma schema_struct_end ce start ds pos :
  bitsizeof_struct ce pos (schemaMembers start ds) = structEnd pos ds.
Proof.
  revert start pos. induction ds; intros; [reflexivity|].
  cbn [bitsizeof_struct schemaMembers structEnd]. now rewrite plain_next, IHds.
Qed.

Local Lemma schema_alignment ce start ds :
  alignof_composite ce (schemaMembers start ds) = schemaAlignment ds.
Proof.
  revert start. induction ds as [|d ds IH]; intro start; [reflexivity|].
  cbn [schemaMembers alignof_composite member_is_padding scalarMember type_member].
  rewrite IH, (proj1 (proj2 (qualified_scalar_layout ce d))). reflexivity.
Qed.
Local Lemma schema_union_extent ce start ds :
  sizeof_union ce (schemaMembers start ds) = largestMember ds 0.
Proof.
  revert start. induction ds as [|d ds IH]; intro start; [reflexivity|].
  cbn [schemaMembers sizeof_union type_member scalarMember].
  rewrite IH, (proj1 (qualified_scalar_layout ce d)). reflexivity.
Qed.

Theorem registered_schema_layout ce defs isUnion tag ds
    (B : build_composite_env defs = OK ce) (I : In (schemaDefinition isUnion tag ds) defs) :
  exists co, PTree.get (N.succ_pos tag) ce = Some co /\ co_members co = schemaMembers O ds /\
    co_su co = aggregateForm isUnion /\ co_alignof co = schemaAlignment ds /\ co_sizeof co = schemaBytes isUnion ds.
Proof.
  destruct (build_composite_env_charact _ _ _ _ _ _ B I) as [co [K [M [A U]]]].
  pose proof (build_composite_env_consistent _ _ B _ _ K) as C.
  pose proof (co_consistent_alignof _ _ C) as Al. rewrite A, M, schema_alignment in Al.
  change (co_alignof co = schemaAlignment ds) in Al.
  exists co. repeat split; try assumption. rewrite (co_consistent_sizeof _ _ C), U, M, Al.
  destruct isUnion; cbn [aggregateForm sizeof_composite schemaBytes].
  - now rewrite schema_union_extent.
  - unfold sizeof_struct. now rewrite schema_struct_end.
Qed.

Local Lemma later_member_names earlier start ds (L : (earlier < start)%nat) :
    existsb (fun m => Pos.eqb (frameId earlier) (name_member m)) (schemaMembers start ds) = false.
Proof.
  revert start L. induction ds as [|d ds IH]; intros; [reflexivity|].
  cbn [schemaMembers existsb name_member scalarMember]. rewrite IH by lia.
  apply Bool.orb_false_iff. split; [apply Pos.eqb_neq; intro E; apply frameId_injective in E; lia|reflexivity].
Qed.

Local Lemma selected_member ce start ds i d pos (I : nth_error ds i = Some d) :
  let id := frameId (start+i) in let ms := schemaMembers start ds in
  namedMember id ms = Some (scalarMember id d) /\
  field_offset_rec ce id ms pos = OK (floorDiv (alignUp (structEnd pos (firstn i ds)) (memberBits d)) 8,Full) /\
  union_field_offset ce id ms = OK (floorDiv (alignUp 0 (memberBits d)) 8,Full).
Proof.
  revert start ds pos I. induction i as [|i IH]; intros start [|h ds] pos I; try discriminate; cbn zeta.
  - injection I as ->. rewrite Nat.add_0_r. cbn [schemaMembers namedMember field_offset_rec union_field_offset name_member scalarMember].
    destruct (ident_eq (frameId start) (frameId start)); [|congruence].
    rewrite later_member_names by lia. cbn [member_is_padding scalarMember orb firstn structEnd].
    split; [reflexivity|]. split; apply plain_layout.
  - cbn [nth_error] in I. cbn [schemaMembers namedMember field_offset_rec union_field_offset name_member scalarMember].
    destruct (ident_eq (frameId (start + S i)) (frameId start)) as [E|E]; [apply frameId_injective in E; lia|].
    rewrite Nat.add_succ_r. cbn [firstn structEnd]. rewrite plain_next.
    exact (IH (S start) ds (afterPlainMember pos h) I).
Qed.

Local Lemma schema_ordered_offset ce isUnion ds slot d (I : memberSlot ds slot = Some d) :
  namedMember (N.succ_pos slot) (schemaMembers O ds) = Some (scalarMember (N.succ_pos slot) d) /\
  memberOffset ce (aggregateForm isUnion) (N.succ_pos slot) (schemaMembers O ds) =
    OK (memberPosition isUnion (memberPrefix ds slot) d, Full).
Proof.
  destruct (selected_member ce O ds (N.to_nat slot) d 0 I) as [N [S U]].
  rewrite Nat.add_0_l, frameId_slot in N, S, U. split; [exact N|].
  destruct isUnion; assumption.
Qed.

Theorem schema_field_resolves ce defs isUnion tag vol ds slot d
    (B : build_composite_env defs = OK ce) (InDefs : In (schemaDefinition isUnion tag ds) defs)
    (I : memberSlot ds slot = Some d)
    (F : projectionFits isUnion ds d (memberPosition isUnion (memberPrefix ds slot) d) = true) :
  let ofs := memberPosition isUnion (memberPrefix ds slot) d in
  exists l, resolveField ce (schemaType isUnion tag vol) (N.succ_pos slot) = Some l /\
    fieldType l = qualifiedScalar (memberKind d) (either (memberVolatile d) vol) /\
    fieldOffset l = ofs /\ fieldSlice l = Full /\ fieldStorage ce l = memberBytes d /\
    co_sizeof (fieldComposite l) = schemaBytes isUnion ds /\ co_alignof (fieldComposite l) = schemaAlignment ds.
Proof.
  cbn zeta. destruct (registered_schema_layout _ _ _ _ _ B InDefs) as [co [C [M [U [A S]]]]].
  set (ofs := memberPosition isUnion (memberPrefix ds slot) d) in *.
  set (id := N.succ_pos slot).
  set (l := Build_FieldLayout (aggregateForm isUnion) (N.succ_pos tag) (qualification vol) co (scalarMember id d) ofs Full).
  destruct (qualified_scalar_layout ce d) as [Size [Al Complete]].
  assert (Bounds : fieldBounds ce l = true).
  { unfold fieldBounds, fieldStorage, fieldAlign, l; cbn [fieldOffset fieldComposite selectedMember fieldSlice
      carrierBytes layout_alignment type_member scalarMember sliceOK].
    rewrite Size, Al, S, A. unfold projectionFits, both in F. repeat rewrite Bool.andb_true_iff in *.
    replace Ptrofs.modulus with 18446744073709551616 by reflexivity.
    tauto. }
  exists l. split.
  - destruct (schema_ordered_offset ce isUnion ds slot d I) as [Name Offset]. fold ofs in Offset.
    assert (R : resolveMember ce (aggregateForm isUnion) (N.succ_pos tag) (qualification vol) id co = Some l).
    { unfold resolveMember. unfold id. rewrite M, Name, Offset. fold id. fold l.
      change ((if (complete_type ce (qualifiedScalar (memberKind d) (memberVolatile d)) && fieldBounds ce l)%bool then Some l else None) = Some l).
      now rewrite Complete, Bounds. }
    destruct isUnion; cbn [schemaType aggregateType aggregateForm resolveField]; unfold resolveComposite; rewrite C, U; exact R.
  - split; [apply member_result_type|]. repeat split; assumption || reflexivity.
Qed.

Definition projectionInput isUnion vol words ref :=
  match decodeMembers words, decodeAddressIndex ref with
  | Some ds, Some i => option_map (fun p => (ds,i,p)) (projectSlot isUnion vol ds i)
  | _, _ => None end.
Definition projectionCode base i p := match p with plainProjection k v _ =>
  Efield base (N.succ_pos i) (qualifiedScalar k v) end.
Definition projectionProducts isUnion tag base (input : list PlainMember * N * PlainProjection) :=
  let '(ds,i,p) := input in (schemaDefinition isUnion tag ds, projectionCode base i p).

Definition ProjectionCorrect isUnion tag vol words ref base (out : composite_definition * expr) :=
  exists ds i d k v ofs,
    decodeMembers words = Some ds /\ decodeAddressIndex ref = Some i /\ memberSlot ds i = Some d /\
    decodeProjection isUnion vol words ref = Some (plainProjection k v ofs) /\
    fst out = schemaDefinition isUnion tag ds /\ typeof (snd out) = qualifiedScalar k v /\
    forall prog : Clight.program, In (fst out) (prog_types prog) ->
      let ge := globalenv prog in
      exists l, FieldDeclared ge (typeof base) (N.succ_pos i) l /\
        snd out = fieldCode base (N.succ_pos i) l /\
        fieldOffset l = ofs /\ fieldSlice l = Full /\ fieldStorage ge l = memberBytes d /\
        co_sizeof (fieldComposite l) = schemaBytes isUnion ds /\ co_alignof (fieldComposite l) = schemaAlignment ds /\
        forall e le m b o, eval_expr ge e le m base (Vptr b o) ->
          forall b' o' bf, eval_lvalue ge e le m (snd out) b' o' bf <->
            b'=b /\ o'=Ptrofs.add o (Ptrofs.repr ofs) /\ bf=Full.

Theorem projectionInput_correct isUnion tag vol words ref base input
    (T : typeof base = schemaType isUnion tag vol) (D : projectionInput isUnion vol words ref = Some input) :
    ProjectionCorrect isUnion tag vol words ref base (projectionProducts isUnion tag base input).
Proof.
  unfold projectionInput in D. destruct (decodeMembers words) as [ds|] eqn:M; [|discriminate].
  destruct (decodeAddressIndex ref) as [i|] eqn:I; [|discriminate].
  unfold projectSlot in D. destruct (memberSlot ds i) as [d|] eqn:L; [|discriminate].
  cbn [bind1] in D. unfold projectMember, projectionAt in D.
  set (ofs := memberPosition isUnion (memberPrefix ds i) d) in *.
  destruct (projectionFits isUnion ds d ofs) eqn:F; [|discriminate]. injection D as <-.
  exists ds,i,d,(memberKind d),(either (memberVolatile d) vol),ofs.
  split; [exact M|]. split; [exact I|]. split; [exact L|]. split.
  { unfold decodeProjection. rewrite M, I. cbn [bind1]. unfold projectSlot. rewrite L.
    cbn [bind1]. unfold projectMember, projectionAt. fold ofs. now rewrite F. }
  split; [reflexivity|]. split; [reflexivity|]. intros prog InDefs. cbn zeta.
  destruct (schema_field_resolves _ _ isUnion tag vol ds i d (prog_comp_env_eq prog) InDefs L F)
    as [l [R [Ty [Offset [FullField [Storage [Size Al]]]]]]].
  assert (Dec : FieldDeclared (globalenv prog) (typeof base) (N.succ_pos i) l).
  { rewrite T. apply resolveField_sound, R. }
  exists l. split; [exact Dec|]. split; [unfold fieldCode; now rewrite Ty|].
  split; [exact Offset|]. split; [exact FullField|]. split; [exact Storage|]. split; [exact Size|]. split; [exact Al|].
  intros e le m b o B. pose proof (field_location _ _ _ _ Dec _ _ _ _ _ B) as V.
  unfold fieldCode in V. now rewrite Offset, FullField, Ty in V.
Qed.

Local Definition certifyProjectionInput isUnion tag vol words ref base (T : typeof base = schemaType isUnion tag vol)
    opt (D : projectionInput isUnion vol words ref = opt) :
    option {out | ProjectionCorrect isUnion tag vol words ref base out} :=
  match opt as found return projectionInput isUnion vol words ref = found -> _ with
  | Some input => fun H => Some (exist _ _ (projectionInput_correct _ _ _ _ _ _ _ T H))
  | None => fun _ => None end D.
Definition certifyProjection isUnion tag vol words ref base (T : typeof base = schemaType isUnion tag vol) :=
  certifyProjectionInput isUnion tag vol words ref base T (projectionInput isUnion vol words ref) eq_refl.

Theorem certifyProjection_exact isUnion tag vol words ref base T :
  option_map (@proj1_sig _ _) (certifyProjection isUnion tag vol words ref base T) =
  option_map (projectionProducts isUnion tag base) (projectionInput isUnion vol words ref).
Proof.
  assert (P : forall opt (D : projectionInput isUnion vol words ref = opt),
    option_map (@proj1_sig _ _) (certifyProjectionInput isUnion tag vol words ref base T opt D) =
    option_map (projectionProducts isUnion tag base) opt) by (intros [x|] D; reflexivity).
  apply P.
Qed.

(* A program can install any such declaration at a fresh tag. *)
Theorem schema_installs ce isUnion tag ds (fresh : PTree.get (N.succ_pos tag) ce = None) :
  exists ce', add_composite_definitions ce [schemaDefinition isUnion tag ds] = OK ce'.
Proof.
  assert (P : forall start fields, complete_members ce (schemaMembers start fields) = true).
  { intros start fields. revert start. induction fields as [|d ds' IH]; intros; [reflexivity|].
    cbn [schemaMembers complete_members type_member scalarMember].
    now rewrite (proj2 (proj2 (qualified_scalar_layout ce d))), IH. }
  cbn [schemaDefinition add_composite_definitions]. unfold composite_of_def. rewrite fresh, P.
  eexists; reflexivity.
Qed.

Theorem certified_projection_exists isUnion tag vol words ref base T p
    (D : decodeProjection isUnion vol words ref = Some p) :
  exists out proof, certifyProjection isUnion tag vol words ref base T = Some (exist _ out proof).
Proof.
  destruct (certifyProjection isUnion tag vol words ref base T) as [[out cert]|] eqn:C; [eauto|].
  pose proof (certifyProjection_exact isUnion tag vol words ref base T) as E. rewrite C in E.
  unfold decodeProjection in D. unfold projectionInput in E.
  destruct (decodeMembers words), (decodeAddressIndex ref); cbn [bind1] in D; try discriminate.
  rewrite D in E; discriminate.
Qed.

Theorem certified_local_projection isUnion tag vol words ref id out
    (Cert : ProjectionCorrect isUnion tag vol words ref (Evar id (schemaType isUnion tag vol)) out)
    (prog : Clight.program) (K : In (fst out) (prog_types prog)) vars n e0 m e m'
    (A : alloc_variables (globalenv prog) e0 m vars e m') (N : NoDup (map fst vars))
    (I : nth_error vars n = Some (id,schemaType isUnion tag vol)) :
  exists k v ofs bytes, decodeProjection isUnion vol words ref = Some (plainProjection k v ofs) /\
    typeof (snd out) = qualifiedScalar k v /\ bytes = scalarObjectBytes k /\
    Ptrofs.unsigned (Ptrofs.repr ofs) = ofs /\
    Mem.range_perm m' (frameBlock (Mem.nextblock m) n) ofs (ofs+bytes) Cur Freeable /\
    forall le b o bf, eval_lvalue (globalenv prog) e le m' (snd out) b o bf <->
      b=frameBlock (Mem.nextblock m) n /\ o=Ptrofs.repr ofs /\ bf=Full.
Proof.
  destruct Cert as [ds [i [d [k [v [ofs [M [Idx [S [P [Def [Ty World]]]]]]]]]]]].
  destruct (World prog K) as [l [D [Code [O [B [Storage _]]]]]].
  assert (Kind : k = memberKind d).
  { unfold decodeProjection in P. rewrite M, Idx in P. cbn [bind1] in P.
    unfold projectSlot in P. rewrite S in P. cbn [bind1] in P. unfold projectMember, projectionAt in P.
    destruct (projectionFits _ _ _ _) in P; congruence. }
  exists k,v,ofs,(memberBytes d). split; [exact P|]. split; [exact Ty|]. split; [now rewrite Kind|].
  pose proof (local_field_live _ _ _ _ _ _ _ _ _ _ _ D A N I) as V. cbn zeta in V.
  now rewrite Code, <- O, <- B, <- Storage.
Qed.

Definition localAggregateBase isUnion tag vol i := Evar (N.succ_pos i) (schemaType isUnion tag vol).
Definition localMemberResult isUnion tag vol words ref i :=
  {out | ProjectionCorrect isUnion tag vol words ref (localAggregateBase isUnion tag vol i) out}.

Definition certifyLocalMember isUnion tag vol words ref localWord :
    option {i : N & localMemberResult isUnion tag vol words ref i} :=
  match decodeAddressIndex localWord with
  | None => None
  | Some localIndex =>
      let base := localAggregateBase isUnion tag vol localIndex in
      option_map (fun cert => existT (localMemberResult isUnion tag vol words ref) localIndex cert)
        (certifyProjection isUnion tag vol words ref base eq_refl)
  end.

Theorem localMember_words_admitted isUnion tag vol words ref localWord localIndex p
    (B : decodeAddressIndex localWord = Some localIndex) (D : decodeProjection isUnion vol words ref = Some p) :
  exists out cert, certifyLocalMember isUnion tag vol words ref localWord = Some (existT (localMemberResult isUnion tag vol words ref) localIndex (exist _ out cert)).
Proof.
  unfold certifyLocalMember. rewrite B.
  destruct (certified_projection_exists isUnion tag vol words ref (localAggregateBase isUnion tag vol localIndex) eq_refl _ D) as [out [cert C]].
  exists out,cert. now rewrite C.
Qed.
