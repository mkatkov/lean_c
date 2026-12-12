From Stdlib Require Import List ZArith Lia String.
From compcert Require Import Coqlib Maps AST Integers Values Memory Globalenvs Ctypes Cop Clight.
From LeanCProof Require Import I32Model IntegerModel FloatModel ObjectModel IntegerValues Execution.
Import ListNotations.
Local Open Scope Z_scope.

Definition integerInit k z :=
  match k with
  | s8 | u8 => Init_int8 (Int.repr z) | s16 | u16 => Init_int16 (Int.repr z)
  | s32 | u32 => Init_int32 (Int.repr z) | s64 | u64 => Init_int64 (Int64.repr z) end.
Definition integerChunk k := match k with
  | s8 => Mint8signed | u8 => Mint8unsigned | s16 => Mint16signed | u16 => Mint16unsigned
  | s32 | u32 => Mint32 | s64 | u64 => Mint64 end.
Definition arrayType k zs := Tarray (intType k) (elementCount zs) noattr.
Definition literalReadonly form := match form with stringStorage => true | tableStorage _ => false end.
Definition literalGlobal form zs : globvar type :=
  {| gvar_info := arrayType (literalKind form) zs; gvar_init := map (integerInit (literalKind form)) zs;
     gvar_readonly := literalReadonly form; gvar_volatile := false |}.

Lemma integer_element_layout ce k z :
  sizeof ce (intType k) = integerBytes k /\ alignof ce (intType k) = integerBytes k /\
  access_mode (intType k) = By_value (integerChunk k) /\ size_chunk (integerChunk k) = integerBytes k /\
  init_data_size (integerInit k z) = integerBytes k /\ Genv.init_data_alignment (integerInit k z) = integerBytes k /\
  0 < integerBytes k.
Proof. destruct k; repeat split; reflexivity. Qed.

Lemma array_layout ce k zs :
  sizeof ce (arrayType k zs) = staticBytes k zs /\ alignof ce (arrayType k zs) = integerBytes k /\
  init_data_list_size (map (integerInit k) zs) = staticBytes k zs.
Proof.
  pose proof (integer_element_layout ce k 0) as [Size [Al _]]. split.
  - cbn [arrayType sizeof]. unfold elementCount, staticBytes, zmul. rewrite Size, Z.max_r by lia. reflexivity.
  - split; [exact Al|]. induction zs as [|z zs IH].
    + unfold staticBytes, zmul, elementCount. cbn. lia.
    + cbn [map init_data_list_size]. rewrite IH, (proj1 (proj2 (proj2 (proj2 (proj2 (integer_element_layout ce k z)))))).
      unfold staticBytes, zmul, elementCount. cbn [List.length]. rewrite Nat2Z.inj_succ. ring.
Qed.

Lemma init_aligned k zs pos (A : (integerBytes k | pos)) :
    Genv.init_data_list_aligned pos (map (integerInit k) zs).
Proof.
  revert pos A. induction zs as [|z zs IH]; intros pos A; [exact I|].
  cbn [map Genv.init_data_list_aligned]. destruct (integer_element_layout (PTree.empty _) k z)
    as [_ [_ [_ [_ [Sz [Al _]]]]]]. rewrite Al,Sz. split; [exact A|].
  apply IH, Z.divide_add_r; [exact A|apply Z.divide_refl].
Qed.

Lemma literal_initializable form zs : let g := literalGlobal form zs in
  Genv.init_data_list_aligned 0 (gvar_init g) /\
  forall id ofs, ~ In (Init_addrof id ofs) (gvar_init g).
Proof.
  split; [apply init_aligned, Z.divide_0_r|]. intros id ofs H.
  apply in_map_iff in H as [z [E _]]. destruct (literalKind form); discriminate.
Qed.

Lemma decodeStaticValues_range k words zs (D : decodeStaticValues k words = Some zs) : Forall (inRange k) zs.
Proof.
  revert zs D. induction words as [|w ws IH]; intros zs D; cbn [decodeStaticValues] in D.
  - injection D as <-. constructor.
  - destruct (decodeStaticValue k w) as [v|] eqn:V; [|discriminate].
    destruct (decodeStaticValues k ws) as [vs|] eqn:R; [|discriminate]. injection D as <-.
    constructor; [|apply IH; reflexivity]. unfold decodeStaticValue in V.
    destruct (decodeInt w) as [t|]; [|discriminate]. destruct t; cbn [bind1 readStaticValue] in V; try discriminate.
    destruct (sameN _ _) in V; [|discriminate]. apply checkInt_some in V as [-> V]. exact V.
Qed.

Theorem storage_domain form words zs (D : decodeStorage form words = Some zs) :
    Forall (inRange (literalKind form)) zs /\ 0 < elementCount zs /\
    staticBytes (literalKind form) zs <= Ptrofs.max_unsigned /\
    exists payload, decodeStaticValues (literalKind form) words = Some payload /\ zs = storageValues form payload.
Proof.
  unfold decodeStorage in D. destruct (decodeStaticValues _ _) as [payload|] eqn:R; [|discriminate].
  cbn [bind1] in D. unfold finishStorage, checkStorageValues in D.
  destruct (fitsStatic _ _) eqn:F; [|discriminate]. injection D as <-.
  pose proof (decodeStaticValues_range _ _ _ R) as V. apply Bool.andb_true_iff in F as [N B].
  split.
  - destruct form; [apply Forall_app; split; [exact V|constructor; [split; compute; congruence|constructor]]|exact V].
  - split; [now apply Z.ltb_lt|]. split; [now apply Z.leb_le|]. eauto.
Qed.

Local Lemma initialized_head (ge : genv) k z m b pos tail
    (R : inRange k z) (H : Genv.load_store_init_data ge m b pos (integerInit k z :: tail)) :
    Mem.load (integerChunk k) m b pos = Some (intValue k z) /\
    Genv.load_store_init_data ge m b (pos + integerBytes k) tail.
Proof.
  destruct k; destruct H as [H T]; split; try exact T; try exact H.
  all: cbn [integerChunk intValue].
  all: try rewrite Mem.load_int8_signed_unsigned; try rewrite Mem.load_int16_signed_unsigned.
  all: rewrite H; cbn [option_map Val.sign_ext].
  all: try rewrite Int.sign_ext_zero_ext by lia.
  all: repeat f_equal.
  all: match type of R with inRange ?k _ =>
    transitivity (Int.repr (convertInt k z)); [|now rewrite convert_preserves] end.
  all: first [apply IntegerValues.small_signed | apply IntegerValues.small_unsigned];
    first [reflexivity | unfold Int.zwordsize, Int.wordsize; cbn; lia | split; reflexivity | exists 16777216; reflexivity | exists 65536; reflexivity].
Qed.

Theorem initialized_element (ge : genv) k zs m b pos i z (R : Forall (inRange k) zs)
    (H : Genv.load_store_init_data ge m b pos (map (integerInit k) zs)) (I : nth_error zs i = Some z) :
    Mem.load (integerChunk k) m b (pos + integerBytes k * Z.of_nat i) = Some (intValue k z).
Proof.
  revert pos i H I. induction R as [|v vs V Vs IH]; intros pos [|i] H I; try discriminate.
  - injection I as ->. rewrite Z.mul_0_r, Z.add_0_r. eapply initialized_head; eassumption.
  - destruct (initialized_head _ _ _ _ _ _ _ V H) as [_ T].
    rewrite Nat2Z.inj_succ. replace (pos + integerBytes k * Z.succ (Z.of_nat i)) with
      ((pos + integerBytes k) + integerBytes k * Z.of_nat i) by ring. eapply IH; eassumption.
Qed.

Definition literalPlace id k zs := Evar id (arrayType k zs).
Definition storagePermission form := if literalReadonly form then Readable else Writable.

(* Array-to-pointer evaluation designates the first byte. Its address-of has
   pointer-to-array type and designates that same block and offset. *)
Theorem global_array_location (ge : genv) e le m id k zs b
    (G : Genv.find_symbol ge id = Some b) (S : PTree.get id e = None) :
    (forall b' o bf, eval_lvalue ge e le m (literalPlace id k zs) b' o bf <->
      b' = b /\ o = Ptrofs.zero /\ bf = Full) /\
    (forall v, eval_expr ge e le m (literalPlace id k zs) v <-> v = Vptr b Ptrofs.zero) /\
    (forall v, eval_expr ge e le m (Eaddrof (literalPlace id k zs) (Tpointer (arrayType k zs) noattr)) v <->
      v = Vptr b Ptrofs.zero).
Proof.
  assert (L : eval_lvalue ge e le m (literalPlace id k zs) b Ptrofs.zero Full) by (apply eval_Evar_global; assumption).
  assert (V : eval_expr ge e le m (literalPlace id k zs) (Vptr b Ptrofs.zero)).
  { eapply eval_Elvalue; [exact L|apply deref_loc_reference; reflexivity]. }
  assert (A : eval_expr ge e le m (Eaddrof (literalPlace id k zs) (Tpointer (arrayType k zs) noattr)) (Vptr b Ptrofs.zero))
    by (apply eval_Eaddrof, L).
  split; [intros b' o bf; split; [intro H; eapply (proj2 (evaluation_unique ge e le m)); eassumption|intros [-> [-> ->]]; exact L]|].
  split; intros v; split; [intro H|intros ->|intro H|intros ->]; auto;
    eapply (proj1 (evaluation_unique ge e le m)); eassumption.
Qed.

Lemma frame_literal_unshadowed ge vars e m m' id (A : alloc_variables ge empty_env m vars e m')
    (Fresh : ~ In id (map fst vars)) : PTree.get id e = None.
Proof.
  assert (P : forall start before ds finish after,
    alloc_variables ge start before ds finish after -> ~ In id (map fst ds) ->
    PTree.get id finish = PTree.get id start).
  { intros start before ds finish after H. induction H; intro F; [reflexivity|].
    cbn in F. rewrite IHalloc_variables by tauto. apply PTree.gso. intros ->; apply F; now left. }
  now rewrite (P _ _ _ _ _ A Fresh), PTree.gempty.
Qed.

Record InitializedLiteral (prog : Clight.program) form id zs m b : Prop := {
  literal_symbol : Genv.find_symbol (globalenv prog) id = Some b;
  literal_definition : Genv.find_var_info (globalenv prog) b = Some (literalGlobal form zs);
  literal_block_valid : Mem.valid_block m b;
  literal_permissions : forall off kind p, Mem.perm m b off kind p <->
    0 <= off < staticBytes (literalKind form) zs /\ perm_order (storagePermission form) p;
  literal_load : forall i z, nth_error zs i = Some z ->
    Mem.load (integerChunk (literalKind form)) m b (integerBytes (literalKind form) * Z.of_nat i) =
      Some (intValue (literalKind form) z)
}.

Theorem static_global_initialized (prog : Clight.program) form id zs m
    (Values : Forall (inRange (literalKind form)) zs)
    (Installed : PTree.get id (prog_defmap prog) = Some (Gvar (literalGlobal form zs)))
    (Init : Genv.init_mem prog = Some m) :
    exists b, InitializedLiteral prog form id zs m b.
Proof.
  apply Genv.find_def_symbol in Installed as [b [Sym Def]].
  apply Genv.find_var_info_iff in Def. exists b. constructor; [exact Sym|exact Def|eapply Genv.find_var_info_not_fresh; eassumption| |].
  - destruct (Genv.init_mem_characterization _ _ Def Init) as [Perm [Bounds _]].
    destruct (array_layout (globalenv prog) (literalKind form) zs) as [_ [_ Size]].
    cbn [literalGlobal gvar_init] in Bounds, Perm. rewrite Size in Bounds, Perm.
    intros off kind p. split; [apply Bounds|]. intros [Range Order].
    assert (P : Mem.perm m b off Cur (storagePermission form)) by (apply Perm, Range).
    eapply Mem.perm_implies; [eapply Mem.perm_cur; exact P|exact Order].
  - destruct (Genv.init_mem_characterization _ _ Def Init) as [_ [_ [Load _]]].
    intros i z I. apply (initialized_element (globalenv prog) _ zs m b 0 i z Values (Load eq_refl) I).
Qed.

(* Frame entry preserves the memory of existing globals. On frame exit even
   a supplied free list cannot touch an unfreeable byte. *)
Lemma frame_entry_keeps_globals ge start m vars e m' P (A : alloc_variables ge start m vars e m') :
  Mem.unchanged_on P m m'.
Proof.
  induction A; [apply Mem.unchanged_on_refl|].
  eapply Mem.unchanged_on_trans; [eapply Mem.alloc_unchanged_on; eassumption|exact IHA].
Qed.

Lemma frame_exit_keeps_globals entries m m' P (F : Mem.free_list m entries = Some m')
    (Safe : forall b off, P b off -> ~ Mem.perm m b off Cur Freeable) : Mem.unchanged_on P m m'.
Proof.
  revert m m' F Safe. induction entries as [|[[block lo] hi] rest IH]; intros.
  - injection F as <-. apply Mem.unchanged_on_refl.
  - cbn [Mem.free_list] in F. destruct (Mem.free m block lo hi) as [next|] eqn:Released; [|discriminate].
    eapply Mem.unchanged_on_trans.
    + apply (Mem.free_unchanged_on _ _ _ _ _ _ Released). intros off R Protected.
      apply (Safe _ _ Protected). exact (Mem.free_range_perm _ _ _ _ _ Released off R).
    + apply (IH _ _ F). intros b off Protected Permission. apply (Safe _ _ Protected).
      exact (Mem.perm_free_3 _ _ _ _ _ Released _ _ _ _ Permission).
Qed.

Theorem static_literal_survives_frame prog form id zs m b (L : InitializedLiteral prog form id zs m b)
    ge vars start e entered released entries
    (A : alloc_variables ge start m vars e entered) (F : Mem.free_list entered entries = Some released) :
  InitializedLiteral prog form id zs released b.
Proof.
  set (P := fun b' (_ : Z) => b' = b).
  pose proof (frame_entry_keeps_globals _ _ _ _ _ _ P A) as Entry.
  destruct L as [Sym Def Valid Perm Load].
  assert (Safe : forall b' off, P b' off -> ~ Mem.perm entered b' off Cur Freeable).
  { intros b' off -> Free. apply (proj2 (Mem.unchanged_on_perm _ _ _ Entry b off Cur Freeable eq_refl Valid)) in Free.
    apply Perm in Free as [_ Free]. unfold storagePermission in Free. destruct (literalReadonly form); inversion Free. }
  pose proof (Mem.unchanged_on_trans _ _ _ _ Entry (frame_exit_keeps_globals _ _ _ _ F Safe)) as Both.
  constructor; [exact Sym|exact Def|eapply Mem.valid_block_unchanged_on; eassumption| |].
  - intros. rewrite <- (Mem.unchanged_on_perm _ _ _ Both b off kind p eq_refl Valid). apply Perm.
  - intros. eapply Mem.load_unchanged_on; [exact Both|intros; reflexivity|auto].
Qed.

Record StaticLiteralCorrect form words id (out : globvar type * expr) : Prop := {
  static_literal_spec : exists zs, decodeStorage form words = Some zs /\
    fst out = literalGlobal form zs /\ snd out = literalPlace id (literalKind form) zs;
  static_literal_type : typeof (snd out) = gvar_info (fst out);
  static_literal_initializer : Genv.init_data_list_aligned 0 (gvar_init (fst out)) /\
    forall sym o, ~ In (Init_addrof sym o) (gvar_init (fst out));
  static_literal_memory : forall zs, decodeStorage form words = Some zs ->
    forall (prog : Clight.program) m, PTree.get id (prog_defmap prog) = Some (Gvar (fst out)) ->
    Genv.init_mem prog = Some m ->
    exists b, InitializedLiteral prog form id zs m b /\
      forall e le current, PTree.get id e = None ->
        (forall l o bf, eval_lvalue (globalenv prog) e le current (snd out) l o bf <->
           l=b /\ o=Ptrofs.zero /\ bf=Full) /\
        (forall v, eval_expr (globalenv prog) e le current (snd out) v <-> v=Vptr b Ptrofs.zero)
}.

Definition staticProducts form id zs := (literalGlobal form zs, literalPlace id (literalKind form) zs).
Theorem storage_word_correct form words id zs (D : decodeStorage form words = Some zs) :
    StaticLiteralCorrect form words id (staticProducts form id zs).
Proof.
  constructor; [exists zs; auto|reflexivity|apply literal_initializable|].
  intros vs V prog m Installed Init. rewrite D in V. injection V as <-.
  destruct (static_global_initialized prog form id zs m (proj1 (storage_domain _ _ _ D)) Installed Init) as [b L].
  exists b. split; [exact L|]. intros e le current Fresh.
  destruct (global_array_location (globalenv prog) e le current id (literalKind form) zs b (literal_symbol _ _ _ _ _ _ L) Fresh) as [Place [Decay _]].
  auto.
Qed.

Local Definition certifyStorageDecoded form words id opt (D : decodeStorage form words = opt) :
  option {out | StaticLiteralCorrect form words id out} :=
  match opt as found return decodeStorage form words = found -> _ with
  | Some zs => fun H => Some (exist _ _ (storage_word_correct _ _ _ _ H))
  | None => fun _ => None end D.
Definition certifyStorage form words id := certifyStorageDecoded form words id (decodeStorage form words) eq_refl.
Theorem certifyStorage_exact form words id :
  option_map (@proj1_sig _ _) (certifyStorage form words id) =
  option_map (staticProducts form id) (decodeStorage form words).
Proof.
  assert (P : forall opt (D : decodeStorage form words = opt),
    option_map (@proj1_sig _ _) (certifyStorageDecoded form words id opt D) =
    option_map (staticProducts form id) opt) by (intros [zs|] D; reflexivity).
  apply P.
Qed.

(* Indexing the global array uses the target element stride and a 64-bit
   unsigned index on the selected target. *)
Definition indexAddress base k ix := Ebinop Oadd base ix (Tpointer (intType k) noattr).
Definition indexRead base k ix := Ederef (indexAddress base k ix) (intType k).
Definition constantIndex (i : N) := Econst_long (Int64.repr (Z.of_N i)) (intType u64).

Lemma index_address_eval (ge : genv) e le m id k zs b ix n
    (Base : eval_expr ge e le m (literalPlace id k zs) (Vptr b Ptrofs.zero))
    (Ty : typeof ix = intType u64)
    (Index : eval_expr ge e le m ix (Vlong (Int64.repr n))) (N : 0 <= n <= Int64.max_unsigned) :
    eval_expr ge e le m (indexAddress (literalPlace id k zs) k ix)
      (Vptr b (Ptrofs.repr (integerBytes k * n))).
Proof.
  eapply eval_Ebinop; [exact Base|exact Index|]. rewrite Ty. cbn [typeof literalPlace].
  change (Some (Vptr b (Ptrofs.add Ptrofs.zero (Ptrofs.mul (Ptrofs.repr (sizeof ge (intType k)))
    (Ptrofs.of_int64 (Int64.repr n))))) = Some (Vptr b (Ptrofs.repr (integerBytes k * n)))).
  rewrite Ptrofs.add_commut, Ptrofs.add_zero, (proj1 (integer_element_layout ge k 0)).
  unfold Ptrofs.of_int64. rewrite Int64.unsigned_repr by exact N.
  unfold Ptrofs.mul. rewrite (Ptrofs.unsigned_repr n N), (Ptrofs.unsigned_repr (integerBytes k))
    by (destruct k; vm_compute; intuition discriminate). reflexivity.
Qed.

Theorem initialized_index_correct (prog : Clight.program) form id zs m b ix i z e le
    (L : InitializedLiteral prog form id zs m b) (S : PTree.get id e = None)
    (Cap : staticBytes (literalKind form) zs <= Ptrofs.max_unsigned)
    (Ty : typeof ix = intType u64)
    (I : eval_expr (globalenv prog) e le m ix (Vlong (Int64.repr (Z.of_nat i))))
    (V : nth_error zs i = Some z) :
    let k := literalKind form in let expr := indexRead (literalPlace id k zs) k ix in
    typeof expr = intType k /\ forall v, eval_expr (globalenv prog) e le m expr v <-> v = intValue k z.
Proof.
  cbn zeta. set (k := literalKind form) in *. pose proof (integer_element_layout (globalenv prog) k z) as [_ [_ [Mode [_ [_ [_ Pos]]]]]].
  assert (Within : (i < List.length zs)%nat) by (apply nth_error_Some; congruence).
  apply Nat2Z.inj_lt in Within. unfold staticBytes, elementCount, zmul in Cap.
  destruct (global_array_location (globalenv prog) e le m id k zs b (literal_symbol _ _ _ _ _ _ L) S) as [_ [Base _]].
  assert (Offset : 0 <= integerBytes k * Z.of_nat i <= Ptrofs.max_unsigned) by nia.
  assert (N : 0 <= Z.of_nat i <= Int64.max_unsigned) by (change (0 <= Z.of_nat i <= Ptrofs.max_unsigned); nia).
  pose proof (index_address_eval _ _ _ _ _ _ _ _ _ _ (proj2 (Base _) eq_refl) Ty I N) as A.
  assert (Read : eval_expr (globalenv prog) e le m (indexRead (literalPlace id k zs) k ix) (intValue k z)).
  { eapply eval_Elvalue; [apply eval_Ederef; exact A|].
    eapply deref_loc_value; [exact Mode|]. cbn [Mem.loadv]. rewrite Ptrofs.unsigned_repr by exact Offset.
    exact (literal_load _ _ _ _ _ _ L i z V). }
  split; [reflexivity|]. intro v. split; [intro E; eapply (proj1 (evaluation_unique _ _ _ _)); eassumption|intros ->; exact Read].
Qed.

Definition staticIndexInput form words ref :=
  match decodeStorage form words, decodeAddressIndex ref with
  | Some zs, Some i => option_map (fun z => (zs,i,z)) (nth_error zs (N.to_nat i))
  | _, _ => None end.
Definition indexProducts form id (input : list Z * N * Z) :=
  let '(zs,i,_) := input in let k := literalKind form in
  (literalGlobal form zs, indexRead (literalPlace id k zs) k (constantIndex i)).
Definition StaticIndexCorrect form words ref id (out : globvar type * expr) :=
  exists zs i z, staticIndexInput form words ref = Some (zs,i,z) /\
    fst out = literalGlobal form zs /\ typeof (snd out) = intType (literalKind form) /\
    forall (prog : Clight.program) m, PTree.get id (prog_defmap prog) = Some (Gvar (fst out)) ->
      Genv.init_mem prog = Some m -> exists b, InitializedLiteral prog form id zs m b /\
        forall e le current, PTree.get id e = None -> InitializedLiteral prog form id zs current b ->
          forall v, eval_expr (globalenv prog) e le current (snd out) v <-> v = intValue (literalKind form) z.

Theorem staticIndex_word_correct form words ref id input (D : staticIndexInput form words ref = Some input) :
    StaticIndexCorrect form words ref id (indexProducts form id input).
Proof.
  pose proof D as Source. unfold staticIndexInput in D. destruct (decodeStorage _ _) as [zs|] eqn:R; [|discriminate].
  destruct (decodeAddressIndex _) as [i|] eqn:Idx; [|discriminate].
  destruct (nth_error zs (N.to_nat i)) as [z|] eqn:V; [|discriminate]. injection D as <-.
  exists zs,i,z. split; [exact Source|]. split; [reflexivity|]. split; [reflexivity|].
  intros prog m Def Init. destruct (storage_domain _ _ _ R) as [Values [_ [Cap _]]].
  destruct (static_global_initialized prog form id zs m Values Def Init) as [b L]. exists b. split; [exact L|].
  intros e le current Fresh Live. apply (proj2 (initialized_index_correct prog form id zs current b (constantIndex i)
    (N.to_nat i) z e le Live Fresh Cap eq_refl ltac:(unfold constantIndex; rewrite N_nat_Z; constructor) V)).
Qed.

Local Definition certifyIndexDecoded form words ref id opt (D : staticIndexInput form words ref = opt) :
    option {out | StaticIndexCorrect form words ref id out} :=
  match opt as found return staticIndexInput form words ref = found -> _ with
  | Some input => fun H => Some (exist _ _ (staticIndex_word_correct _ _ _ _ _ H))
  | None => fun _ => None end D.
Definition certifyStaticIndex form words ref id :=
  certifyIndexDecoded form words ref id (staticIndexInput form words ref) eq_refl.
Theorem certifyStaticIndex_exact form words ref id :
  option_map (@proj1_sig _ _) (certifyStaticIndex form words ref id) =
  option_map (indexProducts form id) (staticIndexInput form words ref).
Proof.
  assert (P : forall opt (D : staticIndexInput form words ref = opt),
    option_map (@proj1_sig _ _) (certifyIndexDecoded form words ref id opt D) =
    option_map (indexProducts form id) opt) by (intros [x|] D; reflexivity).
  apply P.
Qed.

Theorem staticIndex_accepts form words ref z (V : staticElement form words ref = Some z) id :
    exists out cert, certifyStaticIndex form words ref id = Some (exist _ out cert).
Proof.
  destruct (certifyStaticIndex form words ref id) as [[out cert]|] eqn:C; [eauto|].
  pose proof (certifyStaticIndex_exact form words ref id) as E. rewrite C in E.
  unfold staticIndexInput in E. unfold staticElement in V.
  destruct (decodeStorage _ _), (decodeAddressIndex ref); cbn [bind1] in V; try discriminate.
  unfold staticElementAt in V. rewrite V in E. discriminate.
Qed.
