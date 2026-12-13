import LeanC.Native.Main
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
def finish := statement.Sreturn (some (.Etempvar (tempId slots.length) (intType .u16)))

def mainFn (n : Input) (code : statement := body) : function :=
  Main.functionOf locals (.Ssequence (setup n) (.Ssequence code finish))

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
abbrev noProviders := Main.noProviders

theorem before_body (n : Input) (m : mem) (xi : ExternalCalls) (code : statement := body) :
    Silent xi (envOf n code) 5 (initial n m code)
      (.State (mainFn n code) code (.Kseq finish .Kstop) empty_env (startTemps n) m) := by
  refine .next (Main.enter _ locals (.Ssequence (setup n) (.Ssequence code finish)) m xi) rfl ?_
  refine .next (Main.begin_sequence _ _ _ _ _ _ _ _ _) rfl ?_
  refine .next ((integerLiteral_exact .s64 n.val).step_set _ _ _ _) rfl ?_
  refine .next (Main.resume_sequence _ _ _ _ _ _ _ _) rfl ?_
  exact .next (Main.begin_sequence _ _ _ _ _ _ _ _ _) rfl (.done _)


def answer (n : Input) := word (n.val % 65536)

private theorem converted (n : Input) : convertInt .u16 n.val = n.val % 65536 := by
  change (n.val - 0).fmod 65536 + 0 = _
  rw [Int.sub_zero, Int.fmod_eq_emod_of_nonneg _ (by decide), Int.add_zero]

private theorem return_value (n : Input) (b : block) (m : mem) (xi : ExternalCalls) (code : statement) tr t :
    step1 xi (envOf n code) (.State (mainFn n code) finish .Kstop empty_env (finalTemps n b) m) tr t ↔
    tr = E0 ∧ t = .Returnstate (.Vint (answer n)) .Kstop m := by
  have read : ExactValue (envOf n code) empty_env (finalTemps n b) m
      (.Etempvar (tempId slots.length) (intType .u16)) (result n) := temp_exact _ (PTree.gss _ _ _)
  have widen : InRange .s32 (convertInt .u16 n.val) := by
    have range := convert_range .u16 n.val
    change 0 ≤ convertInt .u16 n.val ∧ convertInt .u16 n.val < 65536 at range
    change -2147483648 ≤ convertInt .u16 n.val ∧ convertInt .u16 n.val < 2147483648
    omega
  have cast := int_cast .u16 .s32 (convert_range .u16 n.val) m
  rw [convert_preserves widen] at cast
  have eq : intValue .s32 (convertInt .u16 n.val) = .Vint (answer n) := by rw [converted]; rfl
  rw [eq] at cast
  exact Main.return_value (mainFn n code) read cast xi tr t

theorem after_body (n : Input) (b : block) (m : mem) (xi : ExternalCalls) (code : statement := body) :
    Silent xi (envOf n code) 2
      (.State (mainFn n code) .Sskip (.Kseq finish .Kstop) empty_env (finalTemps n b) m)
      (.Returnstate (.Vint (answer n)) .Kstop m) :=
  .next (Main.resume_sequence _ _ _ _ _ _ _ _) rfl (.next (return_value n b m xi code) rfl (.done _))


variable {left right : CExpr (ScopedDraft slots) (CPointerType element.type)}

/-- Close the generally computed write and read over the same harness. -/
theorem completeAt (writeAt : Heap.Pointer element left) (readAt : Heap.Pointer element right)
    (n : Input)
    (writeRoot : writeAt.atRoot (bindings n) = fun P => P ptr)
    (readRoot : readAt.atRoot (bindings n) = fun P => P ptr)
    (index : Fin n.val.toNat) {w r : Nat}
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
  refine (runAt (linked n code).1 (linked n code).2 writeAt readAt n writeRoot readRoot
    index writePath readPath m xi (mainFn n code) (.Kseq finish .Kstop)).thenDo ?_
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
  exact completeAt (.var ptr) (.var ptr) n rfl rfl i
    (.var (Nat.zero_le _)) (.var (Nat.zero_le _)) xi

theorem all_starts (n : Input) (xi : ExternalCalls) {s : state} (start : initial_state (harness n) s) :
    Total xi (envOf n) s fun xs last =>
      final_state last (answer n) ∧ events xs = E0 ∧ Budget s xs last 21 (n.val.toNat * 2 + 8) 0 := by
  obtain ⟨s', other, total⟩ := complete n xi
  rw [Main.initial_unique start other]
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
