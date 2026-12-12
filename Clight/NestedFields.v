From Stdlib Require Import List ZArith Lia.
From compcert Require Import Coqlib Maps Errors AST Integers Values Memory Ctypes Clight.
From LeanCProof Require Import LocalObjects CompositeFields.
Import ListNotations.
Local Open Scope Z_scope.

Lemma parent_extent ce parent id l (D : FieldDeclared ce parent id l) :
    sizeof ce parent = co_sizeof (fieldComposite l).
Proof.
  rewrite (field_parent _ _ _ _ D). destruct (fieldForm l); cbn [aggregateType sizeof];
    now rewrite (field_registered _ _ _ _ D).
Qed.

Lemma full_field_storage ce l (F : fieldSlice l = Full) : fieldStorage ce l = sizeof ce (fieldType l).
Proof.
  unfold fieldStorage, carrierBytes. rewrite F. unfold fieldType, memberResult.
  destruct (type_member (selectedMember l)); reflexivity.
Qed.

Record NestedLocation := {
  nestedCode : expr; nestedOffset : Z; nestedSlice : bitfield; nestedBytes : Z
}.
Definition lastField ce base id l :=
  Build_NestedLocation (fieldCode base id l) (fieldOffset l) (fieldSlice l) (fieldStorage ce l).
Definition prependField l rest :=
  Build_NestedLocation (nestedCode rest) (fieldOffset l + nestedOffset rest) (nestedSlice rest) (nestedBytes rest).

(* Clight evaluates an intermediate aggregate lvalue by copy, producing the
   pointer at which the next Efield rule looks up its member. *)
Inductive FieldPath (ge : genv) : expr -> list ident -> NestedLocation -> Prop :=
  | path_last base id l : FieldDeclared ge (typeof base) id l ->
      FieldPath ge base [id] (lastField ge base id l)
  | path_step base id l next ids rest : FieldDeclared ge (typeof base) id l -> fieldSlice l = Full ->
      access_mode (fieldType l) = By_copy ->
      FieldPath ge (fieldCode base id l) (next :: ids) rest ->
      FieldPath ge base (id :: next :: ids) (prependField l rest).

Theorem path_extent ge base ids out (P : FieldPath ge base ids out) :
    0 <= nestedOffset out /\ 0 < nestedBytes out /\ nestedOffset out + nestedBytes out <= sizeof ge (typeof base).
Proof.
  induction P as [base id l D|base id l next ids rest D F Mode Path IH];
    destruct (checked_field_extent _ _ _ _ D) as [O [S [E _]]]; rewrite (parent_extent _ _ _ _ D).
  - cbn. auto.
  - change (0 <= nestedOffset rest /\ 0 < nestedBytes rest /\ nestedOffset rest + nestedBytes rest <= sizeof ge (fieldType l)) in IH.
    rewrite <- (full_field_storage ge l F) in IH. cbn. lia.
Qed.

Theorem path_live_location ge base ids out (P : FieldPath ge base ids out) e le m b o kind perm
    (B : eval_expr ge e le m base (Vptr b o))
    (Fits : Ptrofs.unsigned o + sizeof ge (typeof base) <= Ptrofs.modulus)
    (Live : Mem.range_perm m b (Ptrofs.unsigned o) (Ptrofs.unsigned o + sizeof ge (typeof base)) kind perm) :
  let start := Ptrofs.unsigned o + nestedOffset out in
  Ptrofs.unsigned (Ptrofs.repr start) = start /\
  Mem.range_perm m b start (start + nestedBytes out) kind perm /\
  forall b' o' bf, eval_lvalue ge e le m (nestedCode out) b' o' bf <->
    b'=b /\ o'=Ptrofs.repr start /\ bf=nestedSlice out.
Proof.
  revert o B Fits Live. induction P as [base id l D|base id l next ids rest D F Mode Path IH]; intros o B Fits Live;
    rewrite (parent_extent _ _ _ _ D) in Fits, Live;
    destruct (field_live_range _ _ _ _ D _ _ _ _ _ Fits Live) as [Offset Range];
    pose proof (field_location _ _ _ _ D _ _ _ _ _ B) as Loc;
    set (mid := Ptrofs.add o (Ptrofs.repr (fieldOffset l))) in *.
  - cbn zeta. cbn [lastField nestedCode nestedOffset nestedBytes nestedSlice]. rewrite <- Offset, Ptrofs.repr_unsigned.
    auto.
  - assert (Eval : eval_expr ge e le m (fieldCode base id l) (Vptr b mid)).
    { eapply eval_Elvalue with (bf := Full); [apply Loc; auto|apply deref_loc_copy; exact Mode]. }
    assert (Sz : sizeof ge (typeof (fieldCode base id l)) = fieldStorage ge l) by (symmetry; apply full_field_storage, F).
    assert (Sub : Ptrofs.unsigned mid + sizeof ge (typeof (fieldCode base id l)) <= Ptrofs.modulus).
    { destruct (checked_field_extent _ _ _ _ D) as [_ [_ [E _]]]. rewrite Sz, Offset. lia. }
    specialize (IH mid Eval Sub ltac:(rewrite Sz; exact Range)).
    cbn zeta in *. cbn [prependField nestedCode nestedOffset nestedBytes nestedSlice].
    rewrite Offset, <- Z.add_assoc in IH. exact IH.
Qed.

Lemma path_parent_layout ge base ids out (P : FieldPath ge base ids out) :
    access_mode (typeof base) = By_copy /\ sizeof ge (typeof base) <= Ptrofs.modulus.
Proof.
  destruct P as [base id l D|base id l next ids rest D F Mode Tail]; split;
    try (rewrite (field_parent _ _ _ _ D); destruct (fieldForm l); reflexivity);
    rewrite (parent_extent _ _ _ _ D); exact (proj1 (proj2 (checked_field_layout _ _ _ _ D))).
Qed.

Theorem path_allocated_local ge id ty ids out (P : FieldPath ge (Evar id ty) ids out)
    vars n e0 before e after (A : alloc_variables ge e0 before vars e after)
    (N : NoDup (map fst vars)) (I : nth_error vars n = Some (id,ty)) :
  let b := frameBlock (Mem.nextblock before) n in
  Ptrofs.unsigned (Ptrofs.repr (nestedOffset out)) = nestedOffset out /\
  Mem.range_perm after b (nestedOffset out) (nestedOffset out + nestedBytes out) Cur Freeable /\
  forall le b' o' bf, eval_lvalue ge e le after (nestedCode out) b' o' bf <->
    b'=b /\ o'=Ptrofs.repr (nestedOffset out) /\ bf=nestedSlice out.
Proof.
  cbn zeta. set (b := frameBlock (Mem.nextblock before) n).
  destruct (local_allocation _ _ _ _ _ _ _ _ _ A N I) as [L [_ Extent]].
  destruct (path_parent_layout _ _ _ _ P) as [Mode Bound].
  assert (B : forall le, eval_expr ge e le after (Evar id ty) (Vptr b Ptrofs.zero)).
  { intro le. eapply eval_Elvalue; [apply eval_Evar_local, L|apply deref_loc_copy, Mode]. }
  assert (Range : Mem.range_perm after b 0 (sizeof ge ty) Cur Freeable).
  { intros z Z. apply Extent, Z. }
  assert (All : forall le, _) by
    (intro le; exact (path_live_location _ _ _ _ P e le after b Ptrofs.zero Cur Freeable (B le) Bound Range)).
  destruct (All (PTree.empty val)) as [O [Live _]].
  split; [exact O|]. split; [exact Live|]. intro le. exact (proj2 (proj2 (All le))).
Qed.

Definition composable l := match fieldSlice l, access_mode (fieldType l) with
  | Full, By_copy => true | _, _ => false end.

Fixpoint resolvePath (ge : genv) base ids : option NestedLocation :=
  match ids with
  | [] => None
  | id :: tail =>
      match resolveField ge (typeof base) id with
      | None => None
      | Some l => match tail with
        | [] => Some (lastField ge base id l)
        | _ :: _ => if composable l then option_map (prependField l) (resolvePath ge (fieldCode base id l) tail) else None
        end
      end
  end.

Theorem resolvePath_sound ge base ids out (D : resolvePath ge base ids = Some out) : FieldPath ge base ids out.
Proof.
  revert base out D. induction ids as [|id tail IH]; intros; [discriminate|].
  cbn [resolvePath] in D. destruct (resolveField _ _ _) as [l|] eqn:L; [|discriminate].
  pose proof (resolveField_sound _ _ _ _ L) as Field. destruct tail as [|next ids].
  - injection D as <-. constructor; exact Field.
  - destruct (composable l) eqn:C; [|discriminate].
    destruct (resolvePath ge (fieldCode base id l) (next :: ids)) as [rest|] eqn:R; [|discriminate]. injection D as <-.
    unfold composable in C. destruct (fieldSlice l) eqn:F, (access_mode (fieldType l)) eqn:M; try discriminate.
    eapply path_step; eauto.
Qed.

Theorem resolvePath_complete ge base ids out (P : FieldPath ge base ids out) :
    resolvePath ge base ids = Some out.
Proof.
  induction P as [base id l D|base id l next ids rest D F Mode P IH].
  - cbn [resolvePath]. now rewrite (resolveField_complete _ _ _ _ D).
  - change (match resolveField ge (typeof base) id with
      | Some found => if composable found then
          option_map (prependField found) (resolvePath ge (fieldCode base id found) (next :: ids)) else None
      | None => None end = Some (prependField l rest)).
    rewrite (resolveField_complete _ _ _ _ D). unfold composable. now rewrite F,Mode,IH.
Qed.

Local Definition certifyResolvedPath ge base ids opt (D : resolvePath ge base ids = opt) :
    option {out | FieldPath ge base ids out} :=
  match opt as found return resolvePath ge base ids = found -> _ with
  | Some out => fun H => Some (exist _ out (resolvePath_sound _ _ _ _ H))
  | None => fun _ => None end D.
Definition certifyPath ge base ids := certifyResolvedPath ge base ids (resolvePath ge base ids) eq_refl.

Theorem certifyPath_exact ge base ids : option_map (@proj1_sig _ _) (certifyPath ge base ids) = resolvePath ge base ids.
Proof.
  assert (P : forall opt (D : resolvePath ge base ids = opt),
    option_map (@proj1_sig _ _) (certifyResolvedPath ge base ids opt D) = opt) by (intros [out|] D; reflexivity).
  apply P.
Qed.

(* Keep the result type and bit slice visible at the client boundary. *)
Local Definition sampleTypes :=
  [Composite 1%positive Struct [Member_plain 1%positive (Tint I8 Unsigned noattr);
    Member_bitfield 2%positive I32 Unsigned noattr 3 false] noattr;
   Composite 2%positive Union [Member_plain 1%positive (Tstruct 1%positive noattr);
    Member_plain 2%positive (Tint I16 Signed noattr)] noattr;
   Composite 3%positive Struct [Member_plain 1%positive (Tint I8 Unsigned noattr);
    Member_plain 2%positive (Tunion 2%positive noattr)] noattr].

Example nested_member_layout :
  forall (ge : genv) (E : build_composite_env sampleTypes = OK (genv_cenv ge)),
  let base := Evar 1%positive (Tstruct 3%positive (mk_attr true None)) in
  exists out, resolvePath ge base [2%positive;1%positive;2%positive] = Some out /\
    typeof (nestedCode out) = Tint I32 Signed (mk_attr true None) /\
    nestedOffset out = 4 /\ nestedSlice out = Bits I32 Unsigned 8 3 /\ nestedBytes out = 4.
Proof.
  intros [symbols ce] E. cbn [genv_cenv] in E. vm_compute in E. injection E as <-.
  eexists; repeat split; reflexivity.
Qed.
