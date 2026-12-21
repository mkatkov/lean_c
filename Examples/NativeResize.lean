import Examples.NativeAdmission
import LeanC.Native.ResizeBranch

namespace Examples.NativeResize
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Resource
open Examples.NativeResources (EventLimit observable)
open Examples.NativeHeap (element)
open Examples.NativeAdmission (slots rules Input bindings check decision count request response base requested)
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Memory
open CompCert4Lean.Lib.Maps CompCert4Lean.Lib.Integers
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

instance (cap : EventLimit) : HistoryLaw Heap.Copy.history observable cap where
  sound _ _ h := by
    change (events _).length ≤ cap.count
    rw [h.1]
    exact Nat.zero_le _

abbrev ctx := CContext.setResource (Heap.resizeLimits slots) (EventLimit.mk 0)

theorem monitored : Heap.PreparedResize ctx check decision base old element count response requested id :=
  ⟨resize.decision,resize.separate,resize.possible,resize.fits,resize.accepted,resize.additional⟩

private theorem tick (size : Nat) :
    Tick (required rules) (withExtras oneStepCosts ctx.store) size := by
  intro s t same
  have h := standard_tick size s t same
  exact ⟨h.1,h.2.1,Nat.zero_le _,trivial⟩

def delivered := monitored.deliver rules tick
def code := delivered.val

theorem same_code : (resize.deliver .nil).val = code := rfl

variable {h h' : CHeap Heap.scalarTarget} {ids : Heap.Blocks} {contents : Heap.Contents}
    {ge : genv} {e : env} {le : temp_env} {m : mem}

/-- The original block contains one U16. A refusal keeps it live.
A grant transfers its two bytes and releases the old generation.
All sizes are runtime inputs to the same Clight statement. -/
theorem execute (i : Input) (original : CDynamicMemoryBlock h ⟨element,1⟩)
    (outcome : CAllocationResult (.resize original) (request i) (response i) h')
    (world : Heap.Realizes h ids m) (agree : Heap.Agrees h contents ids m)
    (init : IntegerMatches (bindings i) le)
    (ready : decision i ≠ 0 →
      Linked ge e (tempId 3) .EF_malloc [intType .u64] Heap.voidPtr ∧
      Linked ge e (tempId 4) .EF_free [Heap.voidPtr] .Tvoid ∧
      PTree.get (tempId 2) le = some (.Vptr (ids original.id) Ptrofs.zero))
    (xi : ExternalCalls) (fn : function) (k : cont) :
    let start := state.State fn code k e le m
    let bytes := i.1.val.toNat * 2
    Total xi ge start fun xs last =>
      (∃ le' after, last = .State fn .Sskip k e le' after ∧
        Heap.Resize.requested outcome ids contents m (tempId 6) (tempId 5) le (events xs) le' after) ∧
      Budget start xs last (6*bytes+20) (bytes+8) (bytes+8) ∧ (events xs).length = 0 := by
  intro start bytes
  apply Total.weaken (delivered.property i original world agree outcome
    (IntegerBindings.restrict init slots) ready)
  rintro xs last ⟨result,time,space,extra,_⟩
  have b : Budget start xs last (3 + max ((Heap.Resize.bounds.get .head).val bytes) 0)
      (max ((Heap.Resize.bounds.get (.tail .head)).peak.val bytes) 0)
      (max ((Heap.Resize.bounds.get (.tail .head)).retained.val bytes) 0) :=
    ⟨time,space.space,space.exit⟩
  obtain ⟨steps,peak,kept⟩ := Heap.Resize.costs bytes
  rw [steps,peak,kept, Nat.max_zero, Nat.max_zero, show 3 + (6*bytes+17) = 6*bytes+20 by omega] at b
  exact ⟨result,b,Nat.eq_zero_of_le_zero extra⟩

end Examples.NativeResize
