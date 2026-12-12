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

def byParity :=
  (prepareRead (env := bindings) quiet table lit (.integer Examples.NativeScalar.parity.term)
    (value := fun i => Static.result lit.source (i.val % 2)
      (by change 0 ≤ i.val % 2 ∧ i.val % 2 < 3; omega))
    (fun i => ⟨_,reads_result (Control.EvalIn.checked Examples.NativeScalar.parity i)
      (by change 0 ≤ i.val % 2 ∧ i.val % 2 < 3; omega)⟩)
    (resolve_original lit Scope)).assign size extra

/-- The index n && (n / n) skips an undefined division at n = 0. -/
theorem monitoredRead : PreparedRead quiet table lit guarded bindings answer :=
  prepareRead quiet table lit guarded sourceRead (resolve_original lit Scope)

def selected := monitoredRead.assign size extra

def delivered := (monitoredRead.covered size extra).deliver

theorem sameCode : delivered.val = selected.code ∧ selected.code = (ready.assign size .nil).code :=
  ⟨rfl,rfl⟩

theorem limits (n : Nat) :
    byParity.steps.val n = 1 ∧ selected.steps.val n = 3 ∧
    selected.space.peak.val n = 0 ∧ selected.space.retained.val n = 0 ∧ globalBytes lit.source = 6 :=
  ⟨rfl,rfl,rfl,rfl,rfl⟩

def temps (i : Input) := (bindings i).temps 1

theorem matched (i : Input) :
    IntegerMatches ((bindings i).inScope [CUInt64Type]) (temps i) :=
  (bindings i).initialized _

/-- The source's test count is observable in the actual number of steps.
The subsequent frame theorem supplies the storage preconditions. -/
theorem guarded_exact (i : Input) {ge : genv} {e : env} {m : mem} {b : block}
    (ready : Static.Initialized ge (tempId 2) lit.source m b) (visible : PTree.get (tempId 2) e = none)
    xi fn k tr last :
    starN (step1 xi) ge (if i.val = 0 then 2 else 3)
      (.State fn selected.code k e (temps i) m) tr last ↔ tr = E0 ∧
      last = .State fn .Sskip k e (PTree.set (tempId 1) (represent (answer i)) (temps i)) m := by
  have read : Reads lit.source ((bindings i).inScope [CUInt64Type]) guarded
      (Static.result lit.source (index i) (inside i)) (tests i) :=
    reads_result (guarded_source i).inScope (inside i)
  have run := (selected.original.1.execute read ((bindings i).fresh [CUInt64Type])
    ready visible (matched i)).2.2 xi fn k
  rw [read_value, show tests i + 1 = (if i.val = 0 then 2 else 3) by unfold tests; split <;> rfl] at run
  exact run.exact tr last

/-- The same initialized memory and program work for all U64 inputs.
Assembly of the frame precedes the expression budget. -/
theorem guarded_read :
    let prog := poolProgram 1 [lit]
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
  obtain ⟨m,e,entered,after,init,alloc,freed,live,all⟩ :=
    monitoredRead.implements size extra
  refine ⟨m,init,e,entered,_,after,alloc,freed,live,?_⟩
  intro i xi fn k start
  apply ((all i).2 xi fn k (temps i) (all i).1).weaken
  intro xs last h
  exact ⟨h.1,h.2.2.2.2.1,Nat.eq_zero_of_le_zero h.2.2.2.2.2.1⟩

end Examples.NativeIndex
