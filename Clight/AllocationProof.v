From Stdlib Require Import ZArith Lia List.
From compcert Require Import Coqlib Maps Integers AST Values Memory Events Globalenvs
  Smallstep Ctypes Cop Clight Clightdefs.
From LeanCProof Require Import AllocationProgram CertifiedExpr Execution I32Lowering.
Import ListNotations.
Local Open Scope Z_scope.

Local Notation iv n := (Vint (Int.repr n)).
Definition input_env (n : Z) (le : temp_env) :=
  0 <= n <= Int.max_signed /\ PTree.get count_id le = Some (iv n).

Section Construction.
Variable output : Z -> Z.
Variable count : CheckedI32 input_env (fun n => n).
Variable payload : CheckedI32 input_env output.
Hypothesis output_range : forall n, 0 <= n <= Int.max_signed -> 0 <= output n < 127.

Local Notation count_ast := (code count).
Local Notation byte_ast := (code payload).
Local Notation program := (allocation_program count_ast byte_ast).
Local Notation ge := (Clight.globalenv program).
Local Notation f := (allocation_main count_ast byte_ast).
Lemma signed_input n (H : 0 <= n <= Int.max_signed) : Int.signed (Int.repr n) = n.
Proof. apply Int.signed_repr. change (-2147483648 <= n <= 2147483647).
  change (0 <= n <= 2147483647) in H. lia. Qed.

Theorem eval_byte n e le m (H : 0 <= n <= Int.max_signed)
    (input : PTree.get count_id le = Some (iv n)) :
  eval_expr ge e le m byte_ast (iv (output n)).
Proof. exact (evaluates payload n le (conj H input) ge e m). Qed.

Lemma byte_repr n (H : 0 <= n <= Int.max_signed) :
    Int.zero_ext 8 (Int.repr (output n)) = Int.repr (output n).
Proof.
  pose proof (output_range n H) as B.
  rewrite <- (Int.repr_unsigned (Int.zero_ext _ _)), Int.zero_ext_mod by (change (0 <= 8 < 32); lia).
  rewrite Int.unsigned_repr by (change (0 <= output n <= 4294967295); lia).
  change (Int.repr (output n mod 256) = Int.repr (output n)). rewrite Z.mod_small by lia. reflexivity.
Qed.

(* Keep the actual CompCert memory operations in the witness. The extent
   excludes malloc's pointer-sized metadata at the negative offset. *)
Record byte_lifetime (n : Z) (before after : mem) (b : block) : Prop := {
  lifetime_steps : exists fresh allocated written,
    Mem.alloc before (- size_chunk Mptr) n = (fresh, b) /\
    Mem.store Mptr fresh b (- size_chunk Mptr) (Vptrofs (Ptrofs.repr n)) = Some allocated /\
    Mem.store Mint8unsigned allocated b 0 (iv (output n)) = Some written /\
    Mem.load Mint8unsigned written b 0 = Some (iv (output n)) /\
    Mem.free written b (- size_chunk Mptr) n = Some after;
  released : forall i, 0 <= i < n -> ~Mem.perm after b i Cur Nonempty
}.

(* The allocated block has exactly n accessible payload offsets. The header lives
   at negative offsets in CompCert’s model. *)
Lemma payload_extent n before after b (life : byte_lifetime n before after b) :
  exists fresh allocated,
    Mem.alloc before (-size_chunk Mptr) n = (fresh,b) /\
    Mem.store Mptr fresh b (-size_chunk Mptr) (Vptrofs (Ptrofs.repr n)) = Some allocated /\
    forall i, 0 <= i -> (Mem.perm allocated b i Cur Freeable <-> i < n).
Proof.
  destruct life as [(fresh & allocated & written & A & S & W & R & F) released].
  exists fresh, allocated. repeat split; try assumption.
  - intro P. apply (Mem.perm_store_2 _ _ _ _ _ _ S) in P.
    apply (Mem.perm_alloc_inv _ _ _ _ _ A) in P. destruct (eq_block b b); [lia|contradiction].
  - intro P. eapply Mem.perm_store_1; [exact S|]. eapply Mem.perm_alloc_2; [exact A|].
    change (-8 <= i < n). lia.
Qed.

Lemma ptr_unsigned n (H : 0 <= n <= Int.max_signed) :
  Ptrofs.unsigned (Ptrofs.repr n) = n.
Proof. apply Ptrofs.unsigned_repr. change (0 <= n <= 2147483647) in H.
  change (0 <= n <= 18446744073709551615). lia. Qed.

Lemma heap_operations n m (H : 0 < n <= Int.max_signed) :
  exists b allocated written after,
    external_call EF_malloc ge [Vptrofs (Ptrofs.repr n)] m E0 (Vptr b Ptrofs.zero) allocated /\
    Mem.store Mint8unsigned allocated b 0 (iv (output n)) = Some written /\
    Mem.load Mint8unsigned written b 0 = Some (iv (output n)) /\
    external_call EF_free ge [Vptr b Ptrofs.zero] written E0 Vundef after /\
    byte_lifetime n m after b.
Proof.
  destruct (Mem.alloc m (- size_chunk Mptr) n) as [fresh b] eqn:A.
  assert (header : Mem.valid_access fresh Mptr b (-size_chunk Mptr) Writable).
  { apply Mem.valid_access_freeable_any. eapply Mem.valid_access_alloc_same; [exact A|lia|lia|].
    exists (-1). reflexivity. }
  destruct (Mem.valid_access_store _ _ _ _ (Vptrofs (Ptrofs.repr n)) header)
    as [allocated S].
  assert (payload_access : Mem.valid_access allocated Mint8unsigned b 0 Writable).
  { eapply Mem.store_valid_access_1; [exact S|]. apply Mem.valid_access_freeable_any.
    eapply Mem.valid_access_alloc_same; [exact A| | |exists 0; reflexivity];
      change (-8 <= 0) || change (0 + 1 <= n); lia. }
  destruct (Mem.valid_access_store _ _ _ _ (iv (output n)) payload_access) as [written W].
  assert (load_byte : Mem.load Mint8unsigned written b 0 = Some (iv (output n))).
  { rewrite (Mem.load_store_same _ _ _ _ _ _ W). simpl. rewrite byte_repr by lia. reflexivity. }
  destruct (Mem.range_perm_free written b (-size_chunk Mptr) n) as [after F].
  { intros i I. eapply Mem.perm_store_1; [exact W|]. eapply Mem.perm_store_1; [exact S|].
    eapply Mem.perm_alloc_2; eauto. }
  exists b, allocated, written, after. split.
  - eapply extcall_malloc_sem_intro; [rewrite ptr_unsigned by lia; exact A|exact S].
  - split; [exact W|]. split; [exact load_byte|]. split.
    + eapply extcall_free_sem_ptr with (sz := Ptrofs.repr n).
      * change (Mem.load Mptr written b (- size_chunk Mptr) = Some (Vptrofs (Ptrofs.repr n))).
        rewrite (Mem.load_store_other _ _ _ _ _ _ W).
        -- rewrite (Mem.load_store_same _ _ _ _ _ _ S). reflexivity.
        -- right; left. lia.
      * change (Mem.free written b (-size_chunk Mptr) (Ptrofs.unsigned (Ptrofs.repr n)) = Some after).
        rewrite ptr_unsigned by lia. exact F.
    + constructor. exists fresh, allocated, written. auto.
      intros i I. eapply Mem.perm_free_2; [exact F|]. change (-8 <= i < n). lia.
Qed.

Definition input_event port x := Event_vload Mint32 port Ptrofs.zero (EVint (Int.repr x)).
Definition grant_value (granted : bool) : Z := if granted then 1 else 0.
Definition input_trace n granted :=
  input_event count_port n :: (if Z.eq_dec n 0 then [] else [input_event grant_port (grant_value granted)]).
Definition result n granted :=
  if Z.eq_dec n 0 then 0 else if granted : bool then output n else 127.
Definition steps n granted : nat :=
  if Z.eq_dec n 0 then 6%nat else if granted : bool then 26%nat else 10%nat.

Lemma read_input dest port b x k le m
    (symbol : Genv.find_symbol ge port = Some b)
    (volatile : Genv.block_is_volatile ge b = true) :
  step1 ge (State f (read_port dest port) k empty_env le m) [input_event port x]
    (State f Sskip k empty_env (PTree.set dest (iv x) le) m).
Proof.
  unfold read_port, step1. eapply step_builtin with (optid := Some dest) (vres := iv x) (vargs := [Vptr b Ptrofs.zero]).
  - econstructor; [apply eval_Eaddrof; apply eval_Evar_global; [apply PTree.gempty|exact symbol]
                   |reflexivity|constructor].
  - apply volatile_load_sem_intro. apply volatile_load_vol with (v := iv x); [exact volatile|exact symbol|constructor].
Qed.

Ltac advance rule :=
  eapply starN_step; [eapply rule| |reflexivity].
Ltac silent_call := eapply starN_step with (t1 := E0); [eapply step_external_function| |reflexivity].
Ltac transition rule :=
  eapply starN_step; [apply rule| |reflexivity].
Ltac temp_value := apply eval_Etempvar; reflexivity.
Ltac global_fn :=
  eapply eval_Elvalue; [apply eval_Evar_global; [apply PTree.gempty | reflexivity] |
                        apply deref_loc_reference; reflexivity].
Ltac done_return :=
  advance step_return_1; [first [temp_value | constructor]|reflexivity|reflexivity|
    apply starN_refl].

Definition temps n g := PTree.set grant_id (iv g) (PTree.set count_id (iv n)
  (create_undef_temps f.(fn_temps))).

Lemma success_execution n m (H : 0 < n <= Int.max_signed) :
  exists after b, byte_lifetime n m after b /\
    starN step1 ge 17
      (State f (success count_ast byte_ast) Kstop empty_env (temps n 1) m) E0
      (Returnstate (iv (output n)) Kstop after).
Proof.
  destruct (heap_operations n m H) as (b & allocated & written & after & malloc & store & load & free & life).
  exists after, b. split; [exact life|].
  transition step_seq.
  advance step_call; [reflexivity|global_fn| |reflexivity|reflexivity|].
  { eapply eval_Econs with (v2 := Vptrofs (Ptrofs.repr n));
      [apply (evaluates count n); split; [lia|reflexivity] | |constructor].
    rewrite code_type.
    change (Some (Vlong (Int64.repr (Int.signed (Int.repr n)))) = Some (Vptrofs (Ptrofs.repr n))).
    rewrite signed_input by lia. change (Some (Vlong (Int64.repr n)) = Some (Vlong (Int64.repr (Ptrofs.unsigned (Ptrofs.repr n))))). rewrite ptr_unsigned by lia. reflexivity. }
  silent_call; [exact malloc|].
  transition step_returnstate. transition step_skip_seq. transition step_seq.
  eapply starN_step; [eapply step_assign with (v := iv (output n))| |reflexivity].
  - apply eval_Ederef. temp_value.
  - apply (eval_byte n); [lia|reflexivity].
  - rewrite code_type. change (Some (Vint (Int.zero_ext 8 (Int.repr (output n)))) = Some (iv (output n))).
    rewrite byte_repr by lia. reflexivity.
  - eapply assign_loc_value; [reflexivity|exact store].
  - transition step_skip_seq. transition step_seq.
    advance step_set.
    + eapply eval_Elvalue; [apply eval_Ederef; temp_value|].
      eapply deref_loc_value; [reflexivity|exact load].
    + transition step_skip_seq. transition step_seq.
      advance step_call; [reflexivity|global_fn| |reflexivity|reflexivity|].
      { econstructor; [temp_value|reflexivity|constructor]. }
      silent_call; [exact free|].
      transition step_returnstate. transition step_skip_seq. done_return.
Qed.

Lemma count_truth n m (H : 0 < n <= Int.max_signed) :
  bool_val (iv n) tint m = Some true.
Proof.
  change (Some (negb (Int.eq (Int.repr n) Int.zero)) = Some true).
  unfold Int.eq. rewrite Int.unsigned_zero, Int.unsigned_repr.
  - destruct (zeq n 0); [lia|reflexivity].
  - change (0 <= n <= 4294967295). change (0 < n <= 2147483647) in H. lia.
Qed.

(* Each admissible observation has a complete execution of one fixed AST.
   The step count includes entry, calls, their returns, and control flow. *)
Theorem program_execution n granted (H : 0 <= n <= Int.max_signed) :
  exists initial final,
    initial_state program (Callstate (Internal f) [] Kstop initial) /\
    starN step1 ge (steps n granted) (Callstate (Internal f) [] Kstop initial)
      (input_trace n granted) (Returnstate (iv (result n granted)) Kstop final) /\
    final_state (Returnstate (iv (result n granted)) Kstop final) (Int.repr (result n granted)) /\
    (if Z.eq_dec n 0 then final = initial else
       if granted then exists b, byte_lifetime n initial final b else final = initial).
Proof.
  assert (init : exists m, Genv.init_mem program = Some m).
  { apply Genv.init_mem_exists. intros id v member. simpl in member.
    destruct member as [E|[E|[E|[E|[E|[]]]]]]; inversion E; subst.
    all: split; [simpl; repeat split; exists 0; reflexivity | intros i o [bad|[]]; discriminate]. }
  destruct init as [m I].
  assert (start : initial_state program (Callstate (Internal f) [] Kstop m)).
  { eapply initial_state_intro; [exact I|reflexivity|reflexivity|reflexivity]. }
  unfold input_trace, result, steps. destruct (Z.eq_dec n 0) as [->|NZ].
  - exists m, m. split; [exact start|]. split; [|split; constructor].
    advance step_internal_function; [econstructor; [constructor|constructor|constructor|reflexivity]|].
    transition step_seq. advance read_input; [reflexivity|reflexivity|].
    transition step_skip_seq. advance step_ifthenelse; [apply (evaluates count 0); split; [exact H|reflexivity]|rewrite code_type; reflexivity|].
    done_return.
  - assert (P : 0 < n <= Int.max_signed) by lia.
    destruct granted.
    + destruct (success_execution n m P) as (after & b & life & run).
      exists m, after. split; [exact start|]. split; [|split; [constructor|eauto]].
      advance step_internal_function; [econstructor; [constructor|constructor|constructor|reflexivity]|].
      transition step_seq. advance read_input; [reflexivity|reflexivity|].
      transition step_skip_seq. advance step_ifthenelse; [apply (evaluates count n); split; [exact H|reflexivity]|rewrite code_type; apply count_truth; exact P|].
      transition step_seq. advance read_input; [reflexivity|reflexivity|].
      transition step_skip_seq. advance step_ifthenelse; [temp_value|reflexivity|]. exact run.
    + exists m, m. split; [exact start|]. split; [|split; constructor].
      advance step_internal_function; [econstructor; [constructor|constructor|constructor|reflexivity]|].
      transition step_seq. advance read_input; [reflexivity|reflexivity|].
      transition step_skip_seq. advance step_ifthenelse; [apply (evaluates count n); split; [exact H|reflexivity]|rewrite code_type; apply count_truth; exact P|].
      transition step_seq. advance read_input; [reflexivity|reflexivity|].
      transition step_skip_seq. advance step_ifthenelse; [temp_value|reflexivity|].
      done_return.
Qed.

Theorem all_prefixes n granted (H : 0 <= n <= Int.max_signed) k initial reached consumed rest
    (start : initial_state program initial)
    (prefix : starN step1 ge k initial consumed reached)
    (inputs : consumed ++ rest = input_trace n granted) :
  exists remaining final,
    (steps n granted = k + remaining)%nat /\
    starN step1 ge remaining reached rest (Returnstate (iv (result n granted)) Kstop final).
Proof.
  destruct (program_execution n granted H) as (m & final & init & witness & ends & life).
  pose proof (initial_unique _ _ _ start init) as E. subst initial.
  destruct (complete_prefix _ _ _ _ _ prefix _ _ _ _ witness (final_stops _ _ _ ends) inputs)
    as [remaining [N R]]. eauto.
Qed.

Theorem all_returns n granted (H : 0 <= n <= Int.max_signed) k initial last code
    (start : initial_state program initial)
    (run : starN step1 ge k initial (input_trace n granted) last)
    (ends : final_state last code) :
  code = Int.repr (result n granted) /\ k = steps n granted.
Proof.
  destruct (all_prefixes n granted H k initial last _ [] start run (app_nil_r _))
    as [remaining [final [N suffix]]].
  inversion suffix; subst.
  - inversion ends. split; congruence || lia.
  - exfalso. eapply (final_stops ge _ _ ends); eauto.
Qed.

Theorem transition_bound n granted : (steps n granted <= 26)%nat.
Proof. unfold steps. destruct (Z.eq_dec n 0), granted; lia. Qed.

End Construction.

(* Clients can project the Clight program or any of its guarantees from one
   value. The contract mentions only the program and its mathematical output. *)
Record AllocationCorrect (output : Z -> Z) (p : Clight.program) : Prop := {
  complete_run : forall n g, 0 <= n <= Int.max_signed ->
    exists fd initial final,
      let start := Callstate fd [] Kstop initial in
      let finish := Returnstate (iv (result output n g)) Kstop final in
      initial_state p start /\
      starN step1 (Clight.globalenv p) (steps n g) start (input_trace n g) finish /\
      final_state finish (Int.repr (result output n g)) /\
      (if Z.eq_dec n 0 then final = initial else
       if g then exists b, byte_lifetime output n initial final b else final = initial);
  every_prefix : forall n g, 0 <= n <= Int.max_signed -> forall k start reached consumed rest,
    initial_state p start -> starN step1 (Clight.globalenv p) k start consumed reached ->
    consumed ++ rest = input_trace n g ->
    exists remaining final, (steps n g = k + remaining)%nat /\
      starN step1 (Clight.globalenv p) remaining reached rest
        (Returnstate (iv (result output n g)) Kstop final);
  every_return : forall n g, 0 <= n <= Int.max_signed -> forall k start last r,
    initial_state p start -> starN step1 (Clight.globalenv p) k start (input_trace n g) last ->
    final_state last r -> r = Int.repr (result output n g) /\ k = steps n g
}.

Definition checked_allocation {output} (count : CheckedI32 input_env (fun n => n))
    (payload : CheckedI32 input_env output)
    (bound : forall n, 0 <= n <= Int.max_signed -> 0 <= output n < 127) :
    { p : Clight.program | AllocationCorrect output p }.
Proof.
  exists (allocation_program (code count) (code payload)). constructor.
  - intros n g H. destruct (program_execution _ count payload bound n g H) as (m & m' & run).
    exists (Internal (allocation_main (code count) (code payload))), m, m'. exact run.
  - exact (all_prefixes _ count payload bound).
  - exact (all_returns _ count payload bound).
Defined.

Import I32Model.

Definition input_bindings (n : Z) (i : N) := match i with N0 => Some n | Npos _ => None end.
Lemma input_matches n le : input_env n le -> matches (input_bindings n) le.
Proof. intros [_ E] [|i] z H; inversion H; subst. exact E. Qed.

Lemma checked_input n le : input_env n le -> checked n = Some n.
Proof. intros [H _]. apply checked_some. split; [reflexivity|].
  change (-2147483648 <= n <= 2147483647). change (0 <= n <= 2147483647) in H. lia.
Qed.

Definition input_count : CheckedI32 input_env (fun n => n).
Proof.
  refine (checkedWord count_word _ eq_refl input_bindings input_matches _).
  intros n le H. exact (checked_input n le H).
Defined.

Definition byte_value n := n mod 127.
Lemma byte_value_range n : 0 <= byte_value n < 127.
Proof. apply Z.mod_pos_bound; lia. Qed.

Definition input_byte : CheckedI32 input_env byte_value.
Proof.
  refine (checkedWord byte_word _ eq_refl input_bindings input_matches _).
  intros n le H. change (bind2 (applyOp remOp) (checked n) (Some 127) = Some (byte_value n)).
  rewrite (checked_input n le H). change (division n 127 (Z.rem n 127) = Some (byte_value n)).
  destruct H as [B _]. change (0 <= n <= 2147483647) in B.
  unfold division. rewrite Z.quot_div_nonneg by lia.
  assert (Q : checked (n / 127) = Some (n / 127)).
  { apply checked_some. split; [reflexivity|]. change (-2147483648 <= n / 127 <= 2147483647).
    split; [pose proof (Z.div_pos n 127 ltac:(lia) ltac:(lia)); lia|apply Z.div_le_upper_bound; lia]. }
  rewrite Q. rewrite Z.rem_mod_nonneg by lia.
  apply checked_some. split; [reflexivity|]. pose proof (byte_value_range n).
  change (-2147483648 <= byte_value n <= 2147483647). lia.
Defined.

Definition certified_example := checked_allocation input_count input_byte (fun n _ => byte_value_range n).

(* Definitional equality ties the standalone public AST to the data projection
   of the certified constructor. This proof has no printer or generated input. *)
Theorem published_correct : AllocationCorrect byte_value AllocationProgram.prog.
Proof. exact (proj2_sig certified_example). Qed.
