import Examples.NativeHeap

namespace Examples.NativeHeap
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.AST (cc_default)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Maps CompCert4Lean.Lib.Integers
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- A closed harness supplies the input as a literal. The allocation,
store, read and free sequence itself is identical for all counts. -/
def setup (n : Input) := statement.Sset (tempId 0) (integerLiteral .s64 n.val)
def finish := statement.Sreturn (some (.Etempvar (tempId 2) (intType .u16)))

def mainFn (n : Input) (code : statement := body) : function :=
  ⟨intType .s32, cc_default, [], [], locals, .Ssequence (setup n) (.Ssequence code finish)⟩

def harness (n : Input) (code : statement := body) : program :=
  ⟨[(tempId 3, .Gfun (.External .EF_malloc [intType .u64] Heap.voidPtr cc_default)),
    (tempId 4, .Gfun (.External .EF_free [Heap.voidPtr] .Tvoid cc_default)),
    (tempId 5, .Gfun (.Internal (mainFn n code)))],
    [tempId 3,tempId 4,tempId 5], tempId 5, [], PTree.empty _, rfl⟩

abbrev envOf (n : Input) (code : statement := body) := globalenv (harness n code)
def initial (n : Input) (m : mem) (code : statement := body) := state.Callstate (.Internal (mainFn n code)) [] .Kstop m

theorem linked (n : Input) (code : statement := body) :
    Linked (envOf n code) empty_env (tempId 3) .EF_malloc [intType .u64] Heap.voidPtr ∧
    Linked (envOf n code) empty_env (tempId 4) .EF_free [Heap.voidPtr] .Tvoid :=
  ⟨⟨rfl,tempId 0,rfl,rfl⟩, ⟨rfl,tempId 1,rfl,rfl⟩⟩

theorem initialized (n : Input) (code : statement := body) : ∃ m, initial_state (harness n code) (initial n m code) := by
  obtain ⟨m, init⟩ := Static.init_exists (harness n code) (by
    intro id v h
    simp [Static.image, harness, CompCert4Lean.Cfrontend.Ctypes.program_of_program] at h
    rcases h with bad | bad | bad <;> cases bad)
  exact ⟨m, .intro (tempId 2) _ _ init rfl rfl rfl⟩

/-- The program makes no calls to a user-supplied external or assembly
provider. CompCert's built-in malloc and free semantics apply directly. -/
def noProviders : ExternalCalls :=
  ⟨⟨fun _ _ _ _ _ _ _ _ => False, by intros; constructor <;> intros <;> contradiction⟩,
   ⟨fun _ _ _ _ _ _ _ _ => False, by intros; constructor <;> intros <;> contradiction⟩⟩

private theorem begin_sequence (xi : ExternalCalls) (ge : genv) f a b k e le m tr t :
    step1 xi ge (.State f (.Ssequence a b) k e le m) tr t ↔
      tr = E0 ∧ t = .State f a (.Kseq b k) e le m := by
  constructor
  · intro h
    cases h with
    | step_seq => exact ⟨rfl,rfl⟩
    | step_skip_or_continue_loop1 | step_skip_break_switch => simp_all
  · rintro ⟨rfl,rfl⟩; exact .step_seq _ _ _ _ _ _ _

private theorem resume_sequence (xi : ExternalCalls) (ge : genv) f b k e le m tr t :
    step1 xi ge (.State f .Sskip (.Kseq b k) e le m) tr t ↔
      tr = E0 ∧ t = .State f b k e le m := by
  constructor
  · intro h
    cases h with
    | step_skip_seq => exact ⟨rfl,rfl⟩
    | step_skip_call _ _ _ _ _ _ bad _ => cases bad
  · rintro ⟨rfl,rfl⟩; exact .step_skip_seq _ _ _ _ _ _

private theorem enter (n : Input) (m : mem) (xi : ExternalCalls) (code : statement) tr t :
    step1 xi (envOf n code) (initial n m code) tr t ↔ tr = E0 ∧
    t = .State (mainFn n code) (mainFn n code).fn_body .Kstop empty_env (create_undef_temps locals) m := by
  constructor
  · intro h
    cases h with
    | step_internal_function _ _ _ _ _ _ _ entry =>
      cases entry with
      | intro _ _ alloc bind temps =>
        cases alloc
        cases bind
        cases temps
        exact ⟨rfl,rfl⟩
  · rintro ⟨rfl,rfl⟩
    exact .step_internal_function _ _ _ _ _ _ _ (.intro _ (.nil _) (.nil _ _) (.nil _) rfl)

theorem before_body (n : Input) (m : mem) (xi : ExternalCalls) (code : statement := body) :
    Silent xi (envOf n code) 5 (initial n m code)
      (.State (mainFn n code) code (.Kseq finish .Kstop) empty_env (startTemps n) m) := by
  refine .next (enter n m xi code) rfl ?_
  refine .next (begin_sequence _ _ _ _ _ _ _ _ _) rfl ?_
  refine .next ((integerLiteral_exact .s64 n.val).step_set _ _ _ _) rfl ?_
  refine .next (resume_sequence _ _ _ _ _ _ _ _) rfl ?_
  exact .next (begin_sequence _ _ _ _ _ _ _ _ _) rfl (.done _)


def answer (n : Input) := word (n.val % 65536)

private theorem converted (n : Input) : convertInt .u16 n.val = n.val % 65536 := by
  change (n.val - 0).fmod 65536 + 0 = _
  rw [Int.sub_zero, Int.fmod_eq_emod_of_nonneg _ (by decide), Int.add_zero]

private theorem return_value (n : Input) (b : block) (m : mem) (xi : ExternalCalls) (code : statement) tr t :
    step1 xi (envOf n code) (.State (mainFn n code) finish .Kstop empty_env (finalTemps n b) m) tr t ↔
    tr = E0 ∧ t = .Returnstate (.Vint (answer n)) .Kstop m := by
  have read : ExactValue (envOf n code) empty_env (finalTemps n b) m
      (.Etempvar (tempId 2) (intType .u16)) (result n) := temp_exact _ (PTree.gss _ _ _)
  have widen : InRange .s32 (convertInt .u16 n.val) := by
    have range := convert_range .u16 n.val
    change 0 ≤ convertInt .u16 n.val ∧ convertInt .u16 n.val < 65536 at range
    change -2147483648 ≤ convertInt .u16 n.val ∧ convertInt .u16 n.val < 2147483648
    omega
  have cast := int_cast .u16 .s32 (convert_range .u16 n.val) m
  rw [convert_preserves widen] at cast
  have eq : intValue .s32 (convertInt .u16 n.val) = .Vint (answer n) := by rw [converted]; rfl
  rw [eq] at cast
  constructor
  · intro step
    cases step with
    | step_return_1 _ _ _ _ _ _ _ _ _ evaluated converted free =>
      cases (read _).mp evaluated
      cases Option.some.inj (cast.symm.trans converted)
      change some m = some _ at free
      cases free
      exact ⟨rfl,rfl⟩
  · rintro ⟨rfl,rfl⟩
    exact .step_return_1 _ _ _ _ _ _ _ _ _ ((read _).mpr rfl) cast rfl

theorem after_body (n : Input) (b : block) (m : mem) (xi : ExternalCalls) (code : statement := body) :
    Silent xi (envOf n code) 2
      (.State (mainFn n code) .Sskip (.Kseq finish .Kstop) empty_env (finalTemps n b) m)
      (.Returnstate (.Vint (answer n)) .Kstop m) :=
  .next (resume_sequence _ _ _ _ _ _ _ _) rfl (.next (return_value n b m xi code) rfl (.done _))


variable {left right : CExpr (ScopedDraft slots) (CPointerType element.type)}

/-- Close the generally computed write and read over the same harness. -/
theorem completeAt (writeAt : Heap.Pointer element left) (readAt : Heap.Pointer element right)
    (writeRoot : writeAt.root = ptr) (readRoot : readAt.root = ptr)
    (n : Input) (index : Fin n.val.toNat) {w r : Nat}
    (writePath : Heap.Pointer.EvalIn (bindings n) n.val.toNat 0 writeAt index.val w)
    (readPath : Heap.Pointer.EvalIn (bindings n) n.val.toNat 0 readAt index.val r)
    (xi : ExternalCalls) :
    let code := bodyAt writeAt readAt
    ∃ s, initial_state (harness n code) s ∧
      Total xi (envOf n code) s fun xs last =>
        final_state last (answer n) ∧ events xs = E0 ∧
        Budget s xs last (5 + ((14 + writeAt.testsBound + readAt.testsBound) + 2)) (n.val.toNat * 2 + 8) 0 := by
  intro code
  obtain ⟨m, initialState⟩ := initialized n code
  refine ⟨_, initialState, (pure_steps (before_body n m xi code)).thenDo ?_⟩
  intro xs mid first
  have silent := first.silent
  have budget := first.budget
  obtain rfl := first.result
  refine (runAt (linked n code).1 (linked n code).2 writeAt readAt writeRoot readRoot
    n index writePath readPath m xi (mainFn n code) (.Kseq finish .Kstop)).thenDo ?_
  rintro ys last ⟨⟨after, rfl, _⟩, bound, quiet⟩
  apply Total.weaken (pure_steps (after_body n m.nextblock after xi code))
  intro zs t rest
  refine ⟨by rw [rest.result]; exact .intro _ _, ?_, ?_⟩
  · rw [events_append, events_append, silent, rest.silent, List.length_eq_zero_iff.mp quiet]
    rfl
  · have all := budget.seq (bound.seq rest.budget)
    simpa only [Nat.add_zero, Nat.zero_add, Nat.max_zero, Nat.zero_max] using all

/-- Include program initialization, entry, input assignment, sequencing
and return. All Clight choices lead to the same result with no events. -/
theorem complete (n : Input) (xi : ExternalCalls) :
    ∃ s, initial_state (harness n) s ∧
      Total xi (envOf n) s fun xs last =>
        final_state last (answer n) ∧ events xs = E0 ∧ Budget s xs last 21 (n.val.toNat * 2 + 8) 0 := by
  let i : Fin n.val.toNat := ⟨0, by omega⟩
  exact completeAt (.var ptr) (.var ptr) rfl rfl n i
    (.var (Nat.zero_le _)) (.var (Nat.zero_le _)) xi

theorem all_starts (n : Input) (xi : ExternalCalls) {s : state} (start : initial_state (harness n) s) :
    Total xi (envOf n) s fun xs last =>
      final_state last (answer n) ∧ events xs = E0 ∧ Budget s xs last 21 (n.val.toNat * 2 + 8) 0 := by
  obtain ⟨s', other, total⟩ := complete n xi
  cases start with
  | intro _ _ _ init symbol found _ =>
    cases other with
    | intro _ _ _ init' symbol' found' _ =>
      cases Option.some.inj (init.symm.trans init')
      cases Option.some.inj (symbol.symm.trans symbol')
      cases Option.some.inj (found.symm.trans found')
      exact total

theorem execution (n : Input) :
    ∃ s last steps, initial_state (harness n) s ∧
      CompCert4Lean.Common.Smallstep.starN (step1 noProviders) (envOf n) steps s E0 last ∧
      steps ≤ 21 ∧ final_state last (answer n) := by
  obtain ⟨s, start, total⟩ := complete n noProviders
  obtain ⟨xs, last, path, final, silent, bound⟩ := total.execution
  rw [silent] at path
  exact ⟨s,last,_,start,path,bound.time,final⟩

end Examples.NativeHeap
