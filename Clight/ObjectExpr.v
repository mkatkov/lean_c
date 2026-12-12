From Stdlib Require Import List ZArith NArith Lia String.
From compcert Require Import Coqlib Maps AST Integers Values Memory Ctypes Clight.
From LeanCProof Require Import I32Model IntegerModel FloatModel ScalarExpr ObjectModel LocalObjects.
Import ListNotations.
Local Open Scope Z_scope.

Definition frameId (slot : nat) := Pos.of_succ_nat slot.
Lemma frameId_number i : Pos.to_nat (frameId i) = S i.
Proof. apply SuccNat2Pos.id_succ. Qed.
Lemma frameId_injective i j : frameId i = frameId j -> i = j.
Proof. intro H. apply (f_equal Pos.to_nat) in H. rewrite !frameId_number in H. lia. Qed.
Lemma frameId_slot i : frameId (N.to_nat i) = N.succ_pos i.
Proof. apply Pos2Nat.inj. rewrite frameId_number. rewrite <- N2Nat.inj_succ. destruct i; reflexivity. Qed.

Definition tempKind d := match d with temporaryValue k => Some k | localObject _ => None end.
Fixpoint frameDeclarations (select : FrameEntry -> option ScalarKind) (start : nat) (ds : list FrameEntry) :=
  match ds with
  | [] => []
  | d :: rest =>
    let tail := frameDeclarations select (S start) rest in
    match select d with Some k => (frameId start, scalarType k) :: tail | None => tail end
  end.
Definition frameVars := frameDeclarations localKind O.
Definition frameTemps := frameDeclarations tempKind O.

Local Lemma frame_member select start ds id ty :
    In (id,ty) (frameDeclarations select start ds) ->
    exists i d k, nth_error ds i = Some d /\ select d = Some k /\ id = frameId (start+i) /\ ty = scalarType k.
Proof.
  revert start. induction ds as [|d ds IH]; intros start I; [contradiction|].
  cbn [frameDeclarations] in I. destruct (select d) as [k|] eqn:D.
  - destruct I as [E|I].
    + injection E as <- <-. exists O,d,k. rewrite Nat.add_0_r. auto.
    + destruct (IH _ I) as [i [v [j [K [F [-> ->]]]]]]. exists (S i),v,j. cbn [nth_error]. rewrite Nat.add_succ_r. auto.
  - destruct (IH _ I) as [i [v [j [K [F [-> ->]]]]]]. exists (S i),v,j. cbn [nth_error]. rewrite Nat.add_succ_r. auto.
Qed.

Lemma frame_names_unique select start ds : NoDup (map fst (frameDeclarations select start ds)).
Proof.
  revert start. induction ds as [|d ds IH]; intros start; [constructor|].
  cbn [frameDeclarations]. destruct (select d) as [k|]; [|apply IH]. constructor; [|apply IH].
  intros I. apply in_map_iff in I as [[id ty] [E I]]. cbn in E. subst id.
  destruct (frame_member _ _ _ _ _ I) as [i [v [j [_ [_ [E _]]]]]]. apply frameId_injective in E. lia.
Qed.

Lemma frame_names_disjoint ds : list_disjoint (map fst (frameVars ds)) (map fst (frameTemps ds)).
Proof.
  intros i j I J E. subst j. apply in_map_iff in I as [[id ty] [A I]], J as [[id' ty'] [B J]].
  cbn in A,B. subst id id'. destruct (frame_member _ _ _ _ _ I) as [n [d [k [K [L [F _]]]]]].
  destruct (frame_member _ _ _ _ _ J) as [n' [d' [k' [K' [T [G _]]]]]]. rewrite F in G.
  apply frameId_injective in G. cbn in G. subst n'. rewrite K in K'. injection K' as <-.
  destruct d; discriminate.
Qed.

Local Lemma frame_local_nth start ds i k (D : nth_error ds i = Some (localObject k)) :
    nth_error (frameDeclarations localKind start ds) (N.to_nat (countObjects (firstn i ds))) =
      Some (frameId (start+i), scalarType k).
Proof.
  revert start ds D. induction i as [|i IH]; intros start [|d ds] D; try discriminate.
  - injection D as ->. rewrite Nat.add_0_r. reflexivity.
  - cbn [nth_error] in D. destruct d; cbn [firstn countObjects frameDeclarations localKind].
    + unfold nextOrdinal. rewrite N2Nat.inj_succ. cbn [nth_error]. rewrite Nat.add_succ_r. apply IH, D.
    + rewrite Nat.add_succ_r. apply IH, D.
Qed.

Lemma scalar_object_layout ge k :
    sizeof ge (scalarType k) = scalarObjectBytes k /\ alignof ge (scalarType k) = scalarObjectBytes k /\
    0 < scalarObjectBytes k /\ complete_type ge (scalarType k) = true.
Proof. destruct k as [[]|[]]; repeat split; reflexivity. Qed.

(* The reference word and declaration list together determine the target AST.
   The pointer's concrete block is specified relative to the calling memory. *)
Definition addressBlock ds slot m := frameBlock (Mem.nextblock m) (N.to_nat (objectOrdinal ds slot)).
Definition addressPlace slot k := Evar (N.succ_pos slot) (scalarType k).
Definition addressExpr slot k := localAddress (N.succ_pos slot) (scalarType k).

Lemma local_addresses_distinct ds i j a b m
    (I : entryAt ds i = Some (localObject a)) (J : entryAt ds j = Some (localObject b)) (D : i <> j) :
    addressBlock ds i m <> addressBlock ds j m.
Proof.
  unfold addressBlock. intro E. apply frameBlock_injective in E.
  pose proof (frame_local_nth O ds _ _ I) as X. pose proof (frame_local_nth O ds _ _ J) as Y.
  change (N.to_nat (countObjects (firstn (N.to_nat i) ds)) = N.to_nat (countObjects (firstn (N.to_nat j) ds))) in E.
  rewrite E, Y in X. injection X as F _. apply frameId_injective in F. apply D, N2Nat.inj. symmetry. exact F.
Qed.

Record LocalAddressCorrect ds slot k place addr : Prop := {
  address_types : typeof place = scalarType k /\ typeof addr = Tpointer (scalarType k) noattr;
  address_layout : forall ge, sizeof ge (scalarType k) = scalarObjectBytes k /\
    alignof ge (scalarType k) = scalarObjectBytes k /\ 0 < scalarObjectBytes k /\ complete_type ge (scalarType k) = true;
  address_declared : entryAt ds slot = Some (localObject k);
  address_frame : forall ge m, exists e m', alloc_variables ge empty_env m (frameVars ds) e m';
  address_live : forall ge e0 m e m', alloc_variables ge e0 m (frameVars ds) e m' ->
    let b := addressBlock ds slot m in
    PTree.get (N.succ_pos slot) e = Some (b,scalarType k) /\
    ~Mem.valid_block m b /\ Mem.valid_block m' b /\ objectExtent m' b (scalarObjectBytes k) /\
    forall le,
      (forall l ofs bf, eval_lvalue ge e le m' place l ofs bf <-> l=b /\ ofs=Ptrofs.zero /\ bf=Full) /\
      (forall v, eval_expr ge e le m' addr v <-> v=Vptr b Ptrofs.zero);
  address_leave : forall ge m e m', alloc_variables ge empty_env m (frameVars ds) e m' ->
    exists released, Mem.free_list m' (blocks_of_env ge e) = Some released;
  address_released : forall ge e m m' before after,
    alloc_variables ge empty_env m (frameVars ds) e m' ->
    Mem.free_list before (blocks_of_env ge e) = Some after ->
    forall ofs p kind, 0 <= ofs < scalarObjectBytes k ->
      ~Mem.perm after (addressBlock ds slot m) ofs kind p
}.

Theorem local_address_correct ds slot k (S : addressKind ds slot = Some k) :
    LocalAddressCorrect ds slot k (addressPlace slot k) (addressExpr slot k).
Proof.
  unfold addressKind in S. destruct (entryAt ds slot) as [[j|j]|] eqn:D; try discriminate. injection S as <-.
  pose proof (frame_local_nth O ds _ _ D) as I. rewrite Nat.add_0_l, frameId_slot in I.
  pose proof (frame_names_unique localKind O ds) as N.
  constructor; [split; reflexivity|intro ge; apply scalar_object_layout|exact D|intros; apply alloc_variables_exists| | |].
  - intros ge e0 m e m' A. destruct (local_allocation _ _ _ _ _ _ _ _ _ A N I) as [L [V P]].
    change (PTree.get (N.succ_pos slot) e = Some (addressBlock ds slot m, scalarType j)) in L.
    split; [exact L|]. split; [apply local_fresh|]. split; [exact V|]. split.
    + rewrite <- (proj1 (scalar_object_layout ge j)). exact P.
    + intro le. apply local_location, L.
  - intros. eapply allocated_frame_releases; eassumption.
  - intros ge e m m' before after A F ofs p kind R. destruct (local_allocation _ _ _ _ _ _ _ _ _ A N I) as [L _].
    eapply local_release; [exact L|exact F|]. rewrite (proj1 (scalar_object_layout ge j)). exact R.
Qed.

Definition lowerAddress spec := match spec with atLocalSlot _ i k =>
  (addressPlace i k, addressExpr i k) end.
Definition AddressWordCorrect words ref (out : AddressSpec * (expr * expr)) :=
  match out with (spec, (place,addr)) => decodeLocalAddress words ref = Some spec /\
    match spec with atLocalSlot ds i k => LocalAddressCorrect ds i k place addr end end.

Theorem localAddressWord_correct words ref spec (D : decodeLocalAddress words ref = Some spec) :
    AddressWordCorrect words ref (spec, lowerAddress spec).
Proof.
  unfold decodeLocalAddress in D. destruct (decodeFrame words) as [ds|] eqn:F; [|discriminate].
  cbn [bind1] in D. unfold readFrameAddress in D. destruct (decodeAddressIndex ref) as [slot|] eqn:I; [|discriminate].
  cbn [bind1] in D. unfold addressAt in D. destruct (addressKind ds slot) as [k|] eqn:S; [|discriminate].
  injection D as <-. split; [unfold decodeLocalAddress; rewrite F; unfold readFrameAddress;
    cbn [bind1]; rewrite I; cbn [bind1]; unfold addressAt; rewrite S; reflexivity|apply local_address_correct, S].
Qed.

Local Definition certifyDecoded words ref opt (D : decodeLocalAddress words ref = opt) :
    option { out : AddressSpec * (expr * expr) | AddressWordCorrect words ref out } :=
  match opt as found return decodeLocalAddress words ref = found -> _ with
  | Some spec => fun H => Some (exist _ (spec, lowerAddress spec) (localAddressWord_correct words ref spec H))
  | None => fun _ => None end D.
Definition certifyLocalAddress words ref := certifyDecoded words ref (decodeLocalAddress words ref) eq_refl.

Theorem certifyLocalAddress_exact words ref :
    option_map (@proj1_sig _ _) (certifyLocalAddress words ref) =
    option_map (fun spec => (spec, lowerAddress spec)) (decodeLocalAddress words ref).
Proof.
  assert (P : forall opt (D : decodeLocalAddress words ref = opt),
    option_map (@proj1_sig _ _) (certifyDecoded words ref opt D) =
    option_map (fun spec => (spec, lowerAddress spec)) opt) by (intros [spec|] D; reflexivity).
  apply P.
Qed.
