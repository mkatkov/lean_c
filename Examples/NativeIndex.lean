import LeanC.Construction
import Examples.NativeUpdates

namespace Examples.NativeIndex
open LeanC LeanC.Clight LeanC.Native LeanC.Native.Resource LeanC.Native.Static
open Examples.NativeControl.Wide Examples.NativeResources
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.Smallstep (starN)
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- Use the existing signed table in the scope of the U64 input. -/
abbrev lit := Examples.NativeStatic.checked
def table := lit.expr Scope

def byParity := certifyIntegerIndexIn (resources := sourceResources) quiet extra size table lit Examples.NativeScalar.parity
  (tempId 2) (tempId 1) (fun i => by change 0 ≤ i.val % 2 ∧ i.val % 2 < 3; omega) fresh
  (resolve_original lit Scope)

def index (i : Input) : Int := if i.val = 0 then 0 else 1
def tests (i : Input) : Nat := if i.val = 0 then 1 else 2

theorem inside (i : Input) : 0 ≤ index i ∧ index i < (lit.source.count : Int) := by
  unfold index
  split <;> decide

/-- The index n && (n / n) skips an undefined division at n = 0. -/
def selected := certifyComputedIndexIn (resources := sourceResources) quiet extra size table lit guarded (tempId 2) (tempId 1)
  (bindings := bindings) (value := index) (tests := tests)
  guarded_source inside fresh (resolve_original lit Scope)

theorem limits (n : Nat) :
    byParity.steps.val n = 1 ∧ selected.steps.val n = 3 ∧
    selected.space.peak.val n = 0 ∧ selected.space.retained.val n = 0 ∧ globalBytes lit.source = 6 :=
  ⟨rfl,rfl,rfl,rfl,rfl⟩

theorem invalid :
    Static.lookup lit.source (-1) = none ∧ Static.lookup lit.source 3 = none := ⟨rfl,rfl⟩

def answer (i : Input) : Int := if i.val = 0 then -32768 else 0

theorem read_value (i : Input) : Static.result lit.source (index i) (inside i) = answer i := by
  have h : Static.lookup lit.source (index i) = some (answer i) := by
    unfold index answer
    split <;> rfl
  exact Option.some.inj ((Option.some_get ((lookup_domain lit.source (index i)).mpr (inside i))).trans h)

def temps (i : Input) : temp_env := PTree.set (tempId 0) (intValue .u64 i.val) (PTree.empty _)

theorem matched (i : Input) : IntegerMatches (bindings i) (temps i) := by
  intro j k x found
  unfold bindings at found
  split at found <;> try contradiction
  rename_i eq
  cases eq
  cases Option.some.inj found
  exact PTree.gss _ _ _

/-- The source's test count is observable in the actual number of steps.
The subsequent frame theorem supplies the storage preconditions. -/
theorem guarded_exact (i : Input) {ge : genv} {e : env} {m : mem} {b : block}
    (ready : Static.Initialized ge (tempId 2) lit.source m b) (visible : PTree.get (tempId 2) e = none)
    xi fn k tr last :
    starN (step1 xi) ge (if i.val = 0 then 2 else 3)
      (.State fn selected.code k e (temps i) m) tr last ↔ tr = E0 ∧
      last = .State fn .Sskip k e (PTree.set (tempId 1) (represent (answer i)) (temps i)) m := by
  have run := (selected.original.1.execute (selected.original.2 i) (fresh i)
    ready visible (matched i)).2.2 xi fn k
  rw [read_value, show tests i + 1 = (if i.val = 0 then 2 else 3) by unfold tests; split <;> rfl] at run
  exact run.exact tr last

/-- The same initialized memory and program work for all U64 inputs.
Assembly of the frame precedes the expression budget. -/
theorem guarded_read :
    let prog := Static.singleton (tempId 2) lit.source
    let ge := globalenv prog
    ∃ m, Genv.init_mem (image prog) = some m ∧
      ∃ e entered b after, alloc_variables ge empty_env m [] e entered ∧
        Mem.free_list entered (blocks_of_env ge e) = some after ∧
        Static.Initialized ge (tempId 2) lit.source after b ∧
        ∀ i xi fn k, let start := state.State fn selected.code k e (temps i) entered
          Total xi ge start fun xs last =>
            last = .State fn .Sskip k e (PTree.set (tempId 1) (represent (answer i)) (temps i)) entered ∧
            Budget start xs last 3 0 0 ∧ (events xs).length = 0 := by
  intro prog ge
  obtain ⟨installed, m, _, init, _⟩ := singleton_ready (tempId 2) lit.source
  obtain ⟨e, entered, b, after, alloc, released, kept, total⟩ :=
    computed_index_in_frame (resources := sourceResources) quiet extra size table lit guarded (tempId 2) (tempId 1)
      (bindings := bindings) (value := index) (tests := tests)
      guarded_source inside fresh (resolve_original lit Scope) installed init [] .nil List.not_mem_nil
  refine ⟨m, init, e, entered, b, after, alloc, released, kept, ?_⟩
  intro i xi fn k start
  apply (total i xi fn k (temps i) (matched i)).weaken
  intro xs last h
  refine ⟨?_, h.2.2.1, Nat.eq_zero_of_le_zero h.2.2.2.1⟩
  rw [h.1, read_value]
  rfl

end Examples.NativeIndex
