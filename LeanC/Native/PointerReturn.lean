import LeanC.Native.ParameterReturn
import LeanC.Native.CopyExecution

/-!
Parameter frames and return from a read-only body. Temporaries may
change and the return may occur under nested control. A returned
pointer must be proven to identify caller storage or null by the
body proof. The frame rule preserves every original caller block.
-/
namespace LeanC.Native.Parameters
open LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {g : genv} {e : env} {ps : List Binding} {initial m next after : mem}
    {fn : function} {k k' : cont} {le : temp_env} {a : expr} {v out : val}
    {xi : ExternalCalls} {steps : Nat}

/-- Reuse a caller's successful load inside the initialized frame and
after release, including a pointer into the middle of an object. -/
theorem Frame.loadv (h : Frame g ps initial e m next after)
    {chunk : CompCert4Lean.Common.AST.memory_chunk} {addr x : val}
    (original : Mem.loadv chunk initial addr = some x) :
    Mem.loadv chunk next addr = some x ∧ Mem.loadv chunk after addr = some x := by
  have keep (mem' : mem) (stable : Mem.unchanged_on
      (fun b _ => Mem.valid_block initial b) initial mem') :
      Mem.loadv chunk mem' addr = some x := by
    cases addr <;> try cases original
    exact Mem.load_unchanged_on _ _ _ _ _ _ _ stable
      (fun i hi => Mem.perm_valid_block _ _ _ _ _
        ((Mem.load_valid_access _ _ _ _ _ original).1 i hi)) original
  exact ⟨keep _ h.entry_preserves,keep _ h.preserves⟩

/-- Temporary declarations change only the initial temporary environment.
Project onto the existing parameter frame to determine the physical
allocation and initialized memory. -/
theorem Frame.enterWithTemps (h : Frame g ps initial e m next after)
    (params : fn.fn_params = formals ps) (vars : fn.fn_vars = [])
    (xi : ExternalCalls) (k : cont) tr last :
    step1 xi g (.Callstate (.Internal fn) (actuals ps) k initial) tr last ↔
      tr = E0 ∧ last = .State fn fn.fn_body k e (create_undef_temps fn.fn_temps) next := by
  constructor
  · intro run
    cases run with
    | step_internal_function _ _ _ _ _ _ _ entry =>
      cases entry with
      | intro pre distinct alloc bind temps =>
        rw [params, vars] at distinct alloc
        rw [params] at bind
        subst_vars
        have shadow := (h.enterBody fn.fn_return fn.fn_body xi k _ _).mp
          (.step_internal_function _ _ _ _ _ _ _ (.intro pre distinct alloc bind rfl))
        cases shadow.2
        exact ⟨rfl,rfl⟩
  · rintro ⟨rfl,rfl⟩
    refine .step_internal_function _ _ _ _ _ _ _ (.intro m ?_ ?_ ?_ rfl)
    · apply norepet
      simpa [params,vars,var_names,names] using h.unique
    · rw [params,vars,List.append_nil]
      exact h.alloc
    · rw [params]
      exact (h.bound.exact _).mpr rfl

/-- Return evaluates its expression in the final temporary environment,
converts the result, releases the parameter slots and discards the
continuations local to this invocation. -/
theorem exitWithTemps (freeSlots : Mem.free_list next (blocks_of_env g e) = some after)
    (read : ExactValue g e le next a v)
    (cast : Cop.sem_cast v (typeof a) fn.fn_return next = some out)
    (xi : ExternalCalls) (k' : cont) tr last :
    step1 xi g (.State fn (.Sreturn (some a)) k' e le next) tr last ↔
      tr = E0 ∧ last = .Returnstate out (call_cont k') after := by
  constructor
  · intro run
    cases run with
    | step_skip_or_continue_loop1 | step_skip_break_switch => simp_all
    | step_return_1 _ _ _ _ _ _ _ _ _ evaluated converted free =>
      cases (read _).mp evaluated
      cases Option.some.inj (cast.symm.trans converted)
      cases Option.some.inj (freeSlots.symm.trans free)
      exact ⟨rfl,rfl⟩
  · rintro ⟨rfl,rfl⟩
    exact .step_return_1 _ _ _ _ _ _ _ _ _ ((read _).mpr rfl) cast freeSlots

theorem Frame.exitWithTemps (h : Frame g ps initial e m next after)
    (read : ExactValue g e le next a v)
    (cast : Cop.sem_cast v (typeof a) fn.fn_return next = some out)
    (xi : ExternalCalls) (k' : cont) tr last :
    step1 xi g (.State fn (.Sreturn (some a)) k' e le next) tr last ↔
      tr = E0 ∧ last = .Returnstate out (call_cont k') after := by
  exact Parameters.exitWithTemps h.free read cast xi k' tr last

/-- The body may update fresh local objects. All frame permissions
must still be released and every old caller block must be preserved. -/
theorem returnAfterUpdates {updated : mem} {args : List val} {peakBytes : Nat}
    (entry : ∀ tr t, step1 xi g (.Callstate (.Internal fn) args k initial) tr t ↔
      tr = E0 ∧ t = .State fn fn.fn_body k e (create_undef_temps fn.fn_temps) next)
    (peak : Extra initial next peakBytes)
    (freeSlots : Mem.free_list updated (blocks_of_env g e) = some after)
    (freed : Extra initial after 0)
    (unchanged : Mem.unchanged_on (fun b _ => Mem.valid_block initial b) initial after)
    (run : Heap.Copy.Runs xi g steps
      (.State fn fn.fn_body k e (create_undef_temps fn.fn_temps) next)
      (.State fn (.Sreturn (some a)) k' e le updated))
    (resume : call_cont k' = k)
    (read : ExactValue g e le updated a v)
    (cast : Cop.sem_cast v (typeof a) fn.fn_return updated = some out) :
    let start := state.Callstate (.Internal fn) args k initial
    Total xi g start (fun xs last =>
      last = .Returnstate out k after ∧ events xs = E0 ∧ xs.length = steps + 2 ∧
      Budget start xs last (steps+2) peakBytes 0 ∧
      Mem.unchanged_on (fun b _ => Mem.valid_block initial b) initial after) := by
  intro start
  refine .step ⟨_,_,(entry _ _).mpr ⟨rfl,rfl⟩⟩ ?_
  intro tr t step
  obtain ⟨rfl,rfl⟩ := (entry _ _).mp step
  apply Total.thenDo run
  rintro xs _ ⟨rfl,silent,len,budget⟩
  have exit := exitWithTemps (fn := fn) freeSlots read cast xi k'
  simp only [resume] at exit
  refine .step ⟨_,_,(exit _ _).mpr ⟨rfl,rfl⟩⟩ ?_
  intro tr t step
  obtain ⟨rfl,rfl⟩ := (exit _ _).mp step
  refine .done ⟨rfl,?_,?_,⟨?_,?_,freed⟩,unchanged⟩
  · rw [events, events_append, silent]
    rfl
  · simp [len]
  · simp [len]
  · intro x here
    rcases List.mem_cons.mp here with rfl | rest
    · exact peak
    rcases List.mem_append.mp rest with mid | last
    · exact peak.trans (budget.space _ mid)
    · rw [List.mem_singleton.mp last]
      exact fun ys unique fresh => Nat.le_trans (freed ys unique fresh) (Nat.zero_le _)

/-- One step to enter the frame and one to release it. The body can stop
at any return site proved to resume the caller. Its temporary updates do
not add live memory beyond the parameter slots. -/
theorem Frame.returnFromBody (h : Frame g ps initial e m next after)
    (params : fn.fn_params = formals ps) (vars : fn.fn_vars = [])
    (run : Heap.Copy.Runs xi g steps
      (.State fn fn.fn_body k e (create_undef_temps fn.fn_temps) next)
      (.State fn (.Sreturn (some a)) k' e le next))
    (resume : call_cont k' = k)
    (read : ExactValue g e le next a v)
    (cast : Cop.sem_cast v (typeof a) fn.fn_return next = some out) :
    let start := state.Callstate (.Internal fn) (actuals ps) k initial
    Total xi g start (fun xs last =>
      last = .Returnstate out k after ∧ events xs = E0 ∧ xs.length = steps + 2 ∧
      Budget start xs last (steps+2) (frameBytes g (formals ps)) 0 ∧
      Mem.unchanged_on (fun b _ => Mem.valid_block initial b) initial after) := by
  exact returnAfterUpdates (h.enterWithTemps params vars xi k) h.space.1 h.free
    h.space.2 h.preserves run resume read cast

end LeanC.Native.Parameters
