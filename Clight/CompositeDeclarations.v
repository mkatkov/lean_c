From Stdlib Require Import List ZArith NArith String Lia.
From compcert Require Import Coqlib Maps Errors AST Integers Values Memory Ctypes Clight Clightdefs.
From LeanCProof Require Import I32Model IntegerModel IntegerValues ObjectModel LocalObjects ObjectExpr
  CompositeFields NestedFields AggregateExpr.
Import ListNotations.
Local Open Scope Z_scope.

(* Use CompCert's own bit-field representation, including its distinct padding
   flag. The long integer carriers have no Clight intsize. *)
Definition nativeMember (id : ident) (d : NativeMember) : option Ctypes.member :=
  match d with
  | scalarField s => Some (scalarMember id s)
  | compositeField u tag v => Some (Member_plain id (schemaType u tag v))
  | arrayField k n v => Some (Member_plain id (Tarray (qualifiedScalar k v) (Z.of_N n) (qualification v)))
  | bitField k n v p =>
      if bitWidthOK k n p then
        match intType k with
        | Tint sz sg _ => Some (Member_bitfield id sz sg (qualification v) (Z.of_N n) p)
        | _ => None end
      else None
  end.

Theorem native_bit_result id k n vol pad m parent
    (D : nativeMember id (bitField k n vol pad) = Some m) :
  memberResult (qualification parent) m =
    qualifiedScalar (FloatModel.scalarInt (bitResultKind k n)) (either vol parent).
Proof.
  cbn [nativeMember] in D. destruct (bitWidthOK k n pad); [|discriminate].
  destruct k; try discriminate; injection D as <-;
    unfold memberResult, bitResultKind, lessZ, toZ; cbn [type_member bitsize_intsize width];
    repeat match goal with
    | |- context [if zlt ?x ?y then _ else _] => destruct (zlt x y)
    | |- context [if ?x <? ?y then _ else _] => destruct (x <? y) eqn:B;
        [apply Z.ltb_lt in B|apply Z.ltb_ge in B]
    end; try lia; destruct vol,parent; reflexivity.
Qed.

Definition memberValid d :=
  match d with bitField k n _ p => bitWidthOK k n p = true | _ => True end.

Theorem nativeMember_exists id d (V : memberValid d) :
  exists m, nativeMember id d = Some m /\ name_member m = id.
Proof.
  destruct d as [s|u tag v|k n v pad|k n v]; try (eexists; split; reflexivity).
  cbn [memberValid] in V. cbn [nativeMember]. rewrite V.
  destruct k; try discriminate; eexists; split; reflexivity.
Qed.

Fixpoint nativeMembers (start : nat) ds : option members :=
  match ds with
  | [] => Some []
  | d :: rest =>
      match nativeMember (frameId start) d, nativeMembers (S start) rest with
      | Some m, Some ms => Some (m :: ms) | _, _ => None end
  end.

Theorem nativeMembers_exists ds (V : Forall memberValid ds) :
  forall start, exists ms, nativeMembers start ds = Some ms.
Proof.
  induction V as [|d rest V Vs IH]; intro start; [eexists; reflexivity|].
  destruct (nativeMember_exists (frameId start) d V) as [m [M _]].
  destruct (IH (S start)) as [ms E]. cbn [nativeMembers]. rewrite M,E. eauto.
Qed.

Theorem nativeMembers_at ds start ms (M : nativeMembers start ds = Some ms) :
  forall i d, nth_error ds i = Some d ->
  exists m, nth_error ms i = Some m /\ nativeMember (frameId (start+i)) d = Some m.
Proof.
  revert start ms M. induction ds as [|h rest IH]; intros start ms M [|i] d At; try discriminate.
  all: cbn [nativeMembers] in M; destruct (nativeMember (frameId start) h) as [m|] eqn:H;
    try discriminate; destruct (nativeMembers (S start) rest) as [tail|] eqn:T; try discriminate;
    injection M as <-.
  - injection At as <-. rewrite Nat.add_0_r. exists m. split; [reflexivity|exact H].
  - rewrite Nat.add_succ_r. exact (IH (S start) tail T i d At).
Qed.

Definition declarationParts row :=
  match decodeAddressIndex (tagWord row), decodeNativeMembers (memberWords row) with
  | Some tag, Some ds => option_map (fun ms => (tag,ms)) (nativeMembers O ds)
  | _, _ => None end.
Definition nativeDefinition row :=
  option_map (fun '(tag,ms) => Composite (N.succ_pos tag) (aggregateForm (unionWord row)) ms noattr)
    (declarationParts row).

Fixpoint nativeDefinitions rows : option (list composite_definition) :=
  match rows with
  | [] => Some []
  | row :: rest =>
      match nativeDefinition row, nativeDefinitions rest with
      | Some d, Some ds => Some (d :: ds) | _, _ => None end
  end.

Lemma definitions_contain rows defs (E : nativeDefinitions rows = Some defs) row (I : In row rows) :
  exists d, nativeDefinition row = Some d /\ In d defs.
Proof.
  revert defs E. induction rows as [|h rest IH]; intros; [contradiction|].
  cbn [nativeDefinitions] in E. destruct (nativeDefinition h) as [d|] eqn:H; [|discriminate].
  destruct (nativeDefinitions rest) as [ds|] eqn:R; [|discriminate]. injection E as <-.
  destruct I as [<-|I]; [exists d; auto using in_eq|].
  destruct (IH I ds eq_refl) as [x [F K]]. exists x. auto using in_cons.
Qed.

(* The certificate binds the exact rows to the composite definitions and to
   the environment built by upstream CompCert. *)
Definition Registered rows (result : list composite_definition * composite_env) :=
  nativeDefinitions rows = Some (fst result) /\ build_composite_env (fst result) = OK (snd result).

Local Definition registerBuilt rows defs (D : nativeDefinitions rows = Some defs)
    built (E : build_composite_env defs = built) :
    option {out | Registered rows out} :=
  match built as found return build_composite_env defs = found -> _ with
  | OK ce => fun H => Some (exist _ (defs,ce) (conj D H))
  | Error _ => fun _ => None end E.

Local Definition registerDecoded rows opt (D : nativeDefinitions rows = opt) :
    option {out | Registered rows out} :=
  match opt as found return nativeDefinitions rows = found -> _ with
  | Some defs => fun H => registerBuilt rows defs H (build_composite_env defs) eq_refl
  | None => fun _ => None end D.

Definition registerDeclarations rows := registerDecoded rows (nativeDefinitions rows) eq_refl.

Theorem registerDeclarations_exact rows :
  option_map (@proj1_sig _ _) (registerDeclarations rows) =
    match nativeDefinitions rows with
    | Some defs => match build_composite_env defs with OK ce => Some (defs,ce) | Error _ => None end
    | None => None end.
Proof.
  unfold registerDeclarations. generalize (eq_refl (nativeDefinitions rows)).
  generalize (nativeDefinitions rows) at 2 3 4. intros [defs|] H; [|reflexivity].
  cbn [registerDecoded]. generalize (eq_refl (build_composite_env defs)).
  generalize (build_composite_env defs) at 2 3 4. intros [ce|why] E; reflexivity.
Qed.

Theorem registered_member rows defs ce (R : Registered rows (defs,ce)) row (I : In row rows) :
  exists tag ds co, decodeAddressIndex (tagWord row) = Some tag /\
    decodeNativeMembers (memberWords row) = Some ds /\
    PTree.get (N.succ_pos tag) ce = Some co /\ co_su co = aggregateForm (unionWord row) /\
    co_attr co = noattr /\ forall i d, nth_error ds i = Some d ->
      exists m, nth_error (co_members co) i = Some m /\ nativeMember (frameId i) d = Some m.
Proof.
  destruct R as [Defs Build]. destruct (definitions_contain _ _ Defs _ I) as [d [D InDefs]].
  unfold nativeDefinition, declarationParts in D.
  destruct (decodeAddressIndex _) as [tag|] eqn:T; [|discriminate].
  destruct (decodeNativeMembers _) as [ds|] eqn:M; [|discriminate].
  destruct (nativeMembers O ds) as [ms|] eqn:S; [|discriminate]. injection D as <-.
  destruct (build_composite_env_charact _ _ _ _ _ _ Build InDefs) as [co [K [A [B U]]]].
  exists tag,ds,co. repeat split; auto. rewrite A. exact (nativeMembers_at _ O _ S).
Qed.

(* Registration coverage uses source-level freshness, declaration order and valid
   widths. It has no premise asserting that CompCert accepts the table. *)
Definition memberReady (prior : list (bool * N)) d :=
  memberValid d /\ match d with compositeField u t _ => In (u,t) prior | _ => True end.

Inductive OrderedRows : list (bool * N) -> list DeclarationWord -> Prop :=
  | ordered_nil prior : OrderedRows prior []
  | ordered_cons prior row rest tag ds :
      decodeAddressIndex (tagWord row) = Some tag ->
      decodeNativeMembers (memberWords row) = Some ds ->
      ~ In tag (map snd prior) -> Forall (memberReady prior) ds ->
      OrderedRows ((unionWord row,tag) :: prior) rest -> OrderedRows prior (row :: rest).

Local Definition tracksTags (ce : composite_env) (prior : list (bool * N)) :=
  forall t, (exists co, PTree.get (N.succ_pos t) ce = Some co) <-> In t (map snd prior).

Local Lemma readyMember_complete ce prior (K : tracksTags ce prior) d id m
    (Ready : memberReady prior d) (M : nativeMember id d = Some m) :
  complete_type ce (type_member m) = true.
Proof.
  destruct d as [[k v]|u tag v|k n v p|k n v].
  - injection M as <-. destruct k as [[]|[]]; reflexivity.
  - injection M as <-. destruct Ready as [_ I].
    assert (F : In tag (map snd prior)) by (apply in_map_iff; exists (u,tag); auto).
    destruct (proj2 (K tag) F) as [co C]. destruct u; cbn; now rewrite C.
  - destruct Ready as [V _]. cbn [nativeMember] in M. cbn [memberValid] in V. rewrite V in M.
    destruct k; try discriminate; injection M as <-; reflexivity.
  - injection M as <-. destruct k as [[]|[]]; reflexivity.
Qed.

Local Lemma readyMembers_complete ce prior (K : tracksTags ce prior) ds (V : Forall (memberReady prior) ds) :
    forall start, exists ms, nativeMembers start ds = Some ms /\ complete_members ce ms = true.
Proof.
  induction V as [|d ds D Ds IH]; intro start; [exists []; auto|].
  destruct (nativeMember_exists (frameId start) d (proj1 D)) as [m [M _]].
  destruct (IH (S start)) as [ms [S C]]. exists (m :: ms).
  cbn [nativeMembers complete_members]. rewrite M,S,C,(readyMember_complete _ _ K _ _ _ D M).
  auto.
Qed.

Local Lemma track_insert ce prior u tag co (K : tracksTags ce prior) :
    tracksTags (PTree.set (N.succ_pos tag) co ce) ((u,tag)::prior).
Proof.
  intro t. cbn [map In snd]. destruct (N.eq_dec tag t) as [->|N].
  - rewrite PTree.gss. split; auto; eexists; reflexivity.
  - rewrite PTree.gso; [rewrite (K t); intuition|]. intro E. apply N. rewrite <- !frameId_slot in E. apply frameId_injective in E. apply N2Nat.inj; congruence.
Qed.

Local Lemma install_ordered prior rows (W : OrderedRows prior rows) :
  forall ce, tracksTags ce prior -> exists defs after,
    nativeDefinitions rows = Some defs /\ add_composite_definitions ce defs = OK after.
Proof.
  induction W as [prior|prior row rest tag ds T M Fresh V W IH]; intros ce K.
  - exists [],ce; auto.
  - destruct (readyMembers_complete _ _ K _ V O) as [ms [Ms Complete]].
    assert (A : PTree.get (N.succ_pos tag) ce = None).
    { destruct (PTree.get _ ce) eqn:A; [|reflexivity]. exfalso. apply Fresh, K. eauto. }
    set (su := aggregateForm (unionWord row)).
    assert (C : exists co, composite_of_def ce (N.succ_pos tag) su ms noattr = OK co).
    { unfold composite_of_def. rewrite A,Complete. eexists; reflexivity. }
    destruct C as [co C]. destruct (IH _ (track_insert ce prior (unionWord row) tag co K)) as [defs [after [D B]]].
    exists (Composite (N.succ_pos tag) su ms noattr :: defs),after. split.
    + cbn [nativeDefinitions]. unfold nativeDefinition, declarationParts. now rewrite T,M,Ms,D.
    + cbn [add_composite_definitions]. now rewrite C.
Qed.

Theorem ordered_registration_exists rows (W : OrderedRows [] rows) :
    exists defs ce, Registered rows (defs,ce).
Proof.
  eapply install_ordered in W; [exact W|].
  intro t. rewrite PTree.gempty. cbn. firstorder discriminate.
Qed.

Corollary ordered_rows_certified rows (W : OrderedRows [] rows) :
    exists out proof, registerDeclarations rows = Some (exist _ out proof).
Proof.
  destruct (ordered_registration_exists rows W) as [defs [ce [D B]]].
  pose proof (registerDeclarations_exact rows) as C.
  change (nativeDefinitions rows = Some defs) in D. change (build_composite_env defs = OK ce) in B.
  rewrite D,B in C.
  destruct (registerDeclarations rows) as [[out proof]|]; [eauto|discriminate].
Qed.

(* A field expression has a value type. Padding and bit slices describe
   members; their ordinary integer result is encoded by its scalar type. *)
Definition resultTypeWord word :=
  match decodeMemberPair word with
  | Some (arrayField k n v) => Some (Tarray (qualifiedScalar k v) (Z.of_N n) (qualification v))
  | Some (scalarField s) => Some (qualifiedScalar (memberKind s) (memberVolatile s))
  | Some (compositeField u tag v) => Some (schemaType u tag v)
  | _ => None end.

Fixpoint fieldIds (words : list string) : option (list ident) :=
  match words with
  | [] => Some []
  | w :: rest => match decodeAddressIndex w, fieldIds rest with
                 | Some i, Some ids => Some (N.succ_pos i :: ids) | _, _ => None end
  end.

Record SelectionInput := selectionInput {
  selectionBase : expr; selectionIds : list ident; selectionType : type
}.

Definition readSelection row vol localWord path result :=
  match decodeAddressIndex (tagWord row), decodeAddressIndex localWord, fieldIds path, resultTypeWord result with
  | Some tag, Some i, Some ids, Some ty =>
      Some (selectionInput (localAggregateBase (unionWord row) tag vol i) ids ty)
  | _, _, _, _ => None end.

Definition SelectionCorrect ge input out :=
  FieldPath ge (selectionBase input) (selectionIds input) out /\ typeof (nestedCode out) = selectionType input.

Definition selectionCode ge row vol localWord path result :=
  match readSelection row vol localWord path result with
  | Some input =>
      match resolvePath ge (selectionBase input) (selectionIds input) with
      | Some out => if type_eq (typeof (nestedCode out)) (selectionType input) then Some out else None
      | None => None end
  | None => None end.

Theorem selectionCode_exact ge row vol localWord path result out :
  selectionCode ge row vol localWord path result = Some out <->
    exists input, readSelection row vol localWord path result = Some input /\ SelectionCorrect ge input out.
Proof.
  unfold selectionCode. destruct (readSelection _ _ _ _ _) as [input|] eqn:E.
  - split.
    + destruct (resolvePath _ _ _) as [found|] eqn:R; [|discriminate].
      destruct (type_eq _ _) as [T|]; [|discriminate]. intro H; injection H as <-.
      exists input. split; [reflexivity|]. split; [eapply resolvePath_sound; exact R|exact T].
    + intros [x [H [P T]]]. injection H as <-. rewrite (resolvePath_complete _ _ _ _ P).
      destruct (type_eq _ _); congruence.
  - split; [discriminate|intros [? [H _]]; discriminate].
Qed.

Definition SelectionCertificate (prog : Clight.program) rows root vol localWord path result out :=
  Registered rows (prog_types prog, prog_comp_env prog) /\ In root rows /\
    exists input, readSelection root vol localWord path result = Some input /\
      SelectionCorrect (globalenv prog) input out.

Local Definition certifySelectionCode (prog : Clight.program) rows root
    (D : nativeDefinitions rows = Some (prog_types prog)) (I : In root rows)
    vol localWord path result code (E : selectionCode (globalenv prog) root vol localWord path result = code) :
    option {out | SelectionCertificate prog rows root vol localWord path result out} :=
  match code as found return selectionCode (globalenv prog) root vol localWord path result = found -> _ with
  | Some out => fun H => Some (exist _ out
      (conj (conj D (prog_comp_env_eq prog)) (conj I (proj1 (selectionCode_exact _ _ _ _ _ _ _) H))))
  | None => fun _ => None end E.

Definition certifySelection (prog : Clight.program) rows root D I vol localWord path result :=
  certifySelectionCode prog rows root D I vol localWord path result
    (selectionCode (globalenv prog) root vol localWord path result) eq_refl.

Theorem certifySelection_exact prog rows root D I vol localWord path result :
  option_map (@proj1_sig _ _) (certifySelection prog rows root D I vol localWord path result) =
  selectionCode (globalenv prog) root vol localWord path result.
Proof.
  unfold certifySelection. generalize (eq_refl (selectionCode (globalenv prog) root vol localWord path result)).
  generalize (selectionCode (globalenv prog) root vol localWord path result) at 2 3 4.
  intros [out|] E; reflexivity.
Qed.

Theorem selection_live ge input out (P : SelectionCorrect ge input out) e le m b o kind perm
    (B : eval_expr ge e le m (selectionBase input) (Vptr b o))
    (Fits : Ptrofs.unsigned o + sizeof ge (typeof (selectionBase input)) <= Ptrofs.modulus)
    (Live : Mem.range_perm m b (Ptrofs.unsigned o)
      (Ptrofs.unsigned o + sizeof ge (typeof (selectionBase input))) kind perm) :
  let start := Ptrofs.unsigned o + nestedOffset out in
  typeof (nestedCode out) = selectionType input /\
  Ptrofs.unsigned (Ptrofs.repr start) = start /\
  Mem.range_perm m b start (start + nestedBytes out) kind perm /\
  forall b' o' bf, eval_lvalue ge e le m (nestedCode out) b' o' bf <->
    b'=b /\ o'=Ptrofs.repr start /\ bf=nestedSlice out.
Proof.
  destruct P as [P T]. split; [exact T|]. eapply path_live_location; eassumption.
Qed.

Local Open Scope string_scope.
Local Definition exampleDefinitions :=
  match nativeDefinitions nestedFieldExample with Some ds => ds | None => [] end.
Local Definition exampleProgram : Clight.program := mkprogram exampleDefinitions [] [] 1%positive I.
Local Definition exampleRoot := nth 2 nestedFieldExample (declarationWord false "" []).
Local Lemma exampleRegistered : nativeDefinitions nestedFieldExample = Some (prog_types exampleProgram).
Proof. reflexivity. Qed.
Local Lemma exampleRootIn : In exampleRoot nestedFieldExample.
Proof. right; right; left; reflexivity. Qed.

Example native_nested_bitfield :
  match certifySelection exampleProgram nestedFieldExample exampleRoot exampleRegistered exampleRootIn
      false "Q" ["1Q"; "Q"; "1Q"] ("V4","") with
  | Some (exist _ out _) =>
      typeof (nestedCode out) = Tint I32 Signed (qualification true) /\
      nestedOffset out = 4 /\ nestedSlice out = Bits I32 Unsigned 8 3 /\ nestedBytes out = 4
  | None => False end.
Proof. vm_compute; auto. Qed.

Example native_nested_inherited_volatile :
  match certifySelection exampleProgram nestedFieldExample exampleRoot exampleRegistered exampleRootIn
      true "Q" ["1Q"; "Q"; "Q"] ("V1","") with
  | Some (exist _ out _) =>
      typeof (nestedCode out) = Tint I8 Unsigned (qualification true) /\
      nestedOffset out = 4 /\ nestedSlice out = Full /\ nestedBytes out = 1
  | None => False end.
Proof. vm_compute; auto. Qed.
