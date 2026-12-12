import Examples.NativeVolatile

namespace Examples.NativeVolatile
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Events (trace E0 Eapp)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Smallstep (starN)
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Maps CompCert4Lean.Lib.Integers
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def locals := [(tempId 3,intType .s32),(tempId 4,intType .s32)]
def finish := statement.Sreturn (some (.Etempvar (tempId 4) (intType .s32)))
def fn := Main.functionOf locals (.Ssequence body finish)
def programWithIO : program :=
  ⟨[(tempId 0,.Gvar (Volatile.global signed.kind)),
    (tempId 1,.Gvar (Volatile.global signed.kind)),
    (tempId 2,.Gvar (Volatile.global byte.kind)),
    (tempId 5,.Gfun (.Internal fn))],
    [tempId 0,tempId 1,tempId 2,tempId 5],tempId 5,[],PTree.empty _,rfl⟩

abbrev ge := globalenv programWithIO
def start (m : mem) := state.Callstate (.Internal fn) [] .Kstop m

theorem initialized : ∃ m, initial_state programWithIO (start m) ∧ Ready ge empty_env m := by
  obtain ⟨m,init⟩ := Volatile.init_exists programWithIO (by
    intro id v h
    simp [Static.image, programWithIO, CompCert4Lean.Cfrontend.Ctypes.program_of_program] at h
    rcases h with ⟨_,rfl⟩ | ⟨_,rfl⟩ | ⟨_,rfl⟩ | bad
    · exact ⟨signed.kind,rfl⟩
    · exact ⟨signed.kind,rfl⟩
    · exact ⟨byte.kind,rfl⟩
    · cases bad)
  have installed := @Volatile.initialized programWithIO
  exact ⟨m,.intro (tempId 3) _ _ init rfl rfl rfl,
    ⟨rfl,@installed (tempId 0) signed.kind m rfl init⟩,
    ⟨rfl,@installed (tempId 1) signed.kind m rfl init⟩,
    ⟨rfl,@installed (tempId 2) byte.kind m rfl init⟩⟩

theorem before_body (xi : ExternalCalls) (m : mem) (g : genv := ge) (k : cont := .Kstop) :
    Silent xi g 2 (.Callstate (.Internal fn) [] k m) (.State fn body (.Kseq finish k) empty_env (create_undef_temps locals) m) :=
  .next (Main.enter g locals (.Ssequence body finish) m xi) rfl
    (.next (Main.begin_sequence _ _ _ _ _ _ _ _ _) rfl (.done _))

theorem after_body (xi : ExternalCalls) (m : mem) {le : temp_env} {z : Int}
    (result : HoldsInt le (tempId 4) .s32 z) (g : genv := ge) (k : cont := .Kstop) :
    Silent xi g 2 (.State fn .Sskip (.Kseq finish k) empty_env le m)
      (.Returnstate (.Vint (word z)) (call_cont k) m) := by
  have read : ExactValue g empty_env le m (.Etempvar (tempId 4) (intType .s32)) (intValue .s32 z) :=
    temp_exact _ result.2
  exact .next (Main.resume_sequence _ _ _ _ _ _ _ _) rfl
    (.next (Main.return_value fn read rfl xi) rfl (.done _))

def Outcome (s : state) (xs : History) (last : state) :=
  (∃ z, Observation (events xs) z ∧ final_state last (word z)) ∧ memoryOf last = memoryOf s ∧
  Budget s xs last 12 0 0 ∧ (events xs).length ≤ 3

def fnCost := costs ⟨fun _ => 12⟩ CResource.zero CResource.zero

def fnPost (m : mem) : ReturnPost := fun tr v after =>
  after = m ∧ ∃ z, Observation tr z ∧ v = .Vint (word z)

/-- The body proof also applies when the same function is called
from another expression. It returns to that caller's continuation. -/
theorem fn_returns (xi : ExternalCalls) {m : mem} {g : genv} (ready : Ready g empty_env m) :
    Returns (required rules) (withExtras fnCost (ctx 3).store) 32 xi g (.Internal fn) [] m (fnPost m) := by
  intro k hk
  apply Total.thenDo (pure_steps (before_body xi m g k))
  intro xs mid setup
  have first := setup.budget
  have quiet := setup.silent
  obtain rfl := setup.result
  apply (run (le := create_undef_temps locals) ready xi fn (.Kseq finish k)).thenDo
  rintro ys _ ⟨⟨le,z,rfl,held,obs⟩,cost,cap⟩
  apply Total.weaken (pure_steps (after_body xi m held g k))
  intro zs last ret
  have traceEq : events (xs ++ (ys ++ zs)) = events ys := by
    rw [events_append, events_append, quiet, ret.silent, CompCert4Lean.Common.Events.E0_right]
    rfl
  have combined := first.seq (cost.seq ret.budget)
  have eq := ret.result
  rw [hk] at eq
  refine ⟨⟨_,_,eq,rfl,z,traceEq.symm ▸ obs,rfl⟩, combined.time,
    ⟨Nat.le_refl _,combined.space,combined.exit⟩,?_,trivial⟩
  change (events _).length ≤ 3
  rw [traceEq]
  exact cap

/-- A single fixed program. No arguments or choices from an external
provider are needed to establish total correctness for all event replies. -/
theorem complete (xi : ExternalCalls) :
    ∃ s, initial_state programWithIO s ∧ Total xi ge s (Outcome s) := by
  obtain ⟨m,initial,ready⟩ := initialized
  refine ⟨_,initial,Total.weaken (fn_returns xi ready .Kstop rfl) ?_⟩
  rintro xs last ⟨⟨_,_,rfl,rfl,z,obs,rfl⟩,time,space,cap,_⟩
  exact ⟨⟨z,obs,.intro _ _⟩,rfl,⟨time,space.space,space.exit⟩,cap⟩

theorem all_starts (xi : ExternalCalls) {s : state} (init : initial_state programWithIO s) :
    Total xi ge s (Outcome s) := by
  obtain ⟨other,initial,total⟩ := complete xi
  rw [Main.initial_unique init initial]
  exact total

variable {xi : ExternalCalls} {s last : state} {n : Nat} {tr : trace} {r : int}

private theorem finished (s : state) : ∀ xs t, Outcome s xs t → ∃ z, final_state t z := by
  rintro _ _ ⟨⟨_,_,done⟩,_⟩
  exact ⟨_,done⟩

theorem all_prefixes (init : initial_state programWithIO s)
    (path : starN (step1 xi) ge n s tr last) :
    ∃ xs, Actual xi ge s xs last ∧ xs.length = n ∧ events xs = tr ∧
      Total xi ge last (fun ys t => Outcome s (xs ++ ys) t) :=
  (all_starts xi init).after_prefix (finished s) path

theorem all_returns (init : initial_state programWithIO s)
    (path : starN (step1 xi) ge n s tr last) (done : final_state last r) :
    (∃ z, Observation tr z ∧ r = word z) ∧ n ≤ 12 ∧ tr.length ≤ 3 ∧
      memoryOf last = memoryOf s ∧
      ∃ xs, Actual xi ge s xs last ∧ xs.length = n ∧ events xs = tr ∧ Budget s xs last 12 0 0 := by
  obtain ⟨xs,actual,rfl,rfl,⟨z,obs,final⟩,same,budget,cap⟩ :=
    (all_starts xi init).all_returns (finished s) path done
  refine ⟨⟨z,obs,?_⟩,budget.time,cap,same,xs,actual,rfl,rfl,budget⟩
  cases done
  cases final
  rfl

end Examples.NativeVolatile
