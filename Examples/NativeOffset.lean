import LeanC.Native.PointerConstruction
import LeanC.Construction
import Examples.NativeHeapMain

namespace Examples.NativeOffset
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Resource
open Examples.NativeHeap
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- Forming p + n produces a pointer without touching the end of the array.
Use an independent temporary so that the original base remains available. -/
theorem form_past (n : Input) {h : CHeap Heap.scalarTarget} {ids : Heap.Blocks}
    {ref : CDynamicMemoryBlock h ⟨element,n.val⟩} {le : temp_env} {m : mem}
    (ready : past.Ready (bindings n) ids ref 0 le m)
    (xi : ExternalCalls) (ge : genv) (fn : function) (k : cont) (e : env) :
    let start := state.State fn (past.addressCode (tempId 6)) k e le m
    let out := Heap.ptrValue element (ids ref.id) n.val.toNat
    Total xi ge start fun xs last =>
      last = .State fn .Sskip k e (PTree.set (tempId 6) out le) m ∧
      Heap.Pointer.Address ids ref n.val.toNat m ∧ Budget start xs last 1 0 0 ∧ events xs = E0 := by
  intro start out
  have fresh : past.Fresh (tempId 6) (bindings n) := by
    constructor
    · exact (by decide : tempId 1 ≠ tempId 6)
    intro i kind x found
    unfold bindings at found
    split at found
    · subst i; decide
    · contradiction
  let c := certifyPointerIn (resources := sourceResources) ctx rules (fun _ : Unit => size n) past (tempId 6)
    (heap := fun _ => h) (count := fun _ => n.val) (fun _ => ref)
    (bindings := fun _ => bindings n) (start := fun _ => 0)
    (pos := fun _ => n.val.toNat) (tests := fun _ => 0)
    (fun _ => past_source n) (fun _ => fresh)
  apply Total.weaken (c.guarantees ((),ids) xi ge fn k e le m ready)
  rintro xs last ⟨⟨_, _, eq, silent, rfl, rfl, _, _, addr⟩, budget, _⟩
  exact ⟨eq, addr, budget, silent⟩

def code := bodyAt writeAt readAt

def endPointer := (pastReady.covered size .nil).deliver
def writeElement := (storeReady.covered size .nil).deliver
def readElement := (readReady.covered size .nil).deliver

def choiceElement := (choiceReady.covered size .nil).deliver
namespace TwoSlots

theorem shared_iff (flag : Bool) (pos : Bool → Nat)
    (bounds : ∀ b, pos b ≤ (cell b).count.toNat) {ids : Heap.Blocks} {m : mem}
    (world : Heap.Realizes (cell flag).heap ids m) :
    (∃ le, selected.Ready ((env flag).inScope scope) ids (cell flag).ref 0 le m ∧
      leftBase.Ready ((env flag).inScope scope) ids (cell flag).ref (pos flag) le m) ↔
      (flag = true → pos flag = 0) :=
  (ready.defined.readyPair_iff (leftDefined pos bounds) flag world).trans (agree_iff flag pos)


end TwoSlots

def differentSlots := (TwoSlots.ready.covered (fun _ => 0) .nil).deliver

/-- The same continuation produces the same statement for both
constructions. No equivalence of arbitrary resource models is assumed. -/
theorem choice_same_read : choiceElement.val = readElement.val :=
  Heap.Pointer.emit_choice (d := element) ptr (.integer previous.term)
    (.integer before.term) (.integer zero.term) rfl
    (fun p => .Sset (tempId slots.length) (Heap.Pointer.loadCode element p))

theorem differentSlots_code :
    differentSlots.val = TwoSlots.selected.readCode (tempId TwoSlots.scope.length) := rfl

/-- The independently delivered statements are the ones in the whole program. -/
theorem delivered_body :
    code = .Ssequence allocate (.Ssequence writeElement.val
      (.Ssequence readElement.val release)) := rfl

theorem delivered_past :
    endPointer.val = past.addressCode (tempId slots.length) := rfl

theorem complete (n : Input) (xi : ExternalCalls) :
    ∃ s, initial_state (harness n code) s ∧
      Total xi (envOf n code) s fun xs last =>
        final_state last (answer n) ∧ events xs = E0 ∧
        Budget s xs last 23 (n.val.toNat * 2 + 8) 0 :=
  completeAt writeAt chooseAt n rfl (chosenSlot n) (index n) (write_source n) (choiceComputes n) xi

theorem execution (n : Input) :
    ∃ s last steps, initial_state (harness n code) s ∧
      CompCert4Lean.Common.Smallstep.starN (step1 noProviders) (envOf n code) steps s E0 last ∧
      steps ≤ 23 ∧ final_state last (answer n) := by
  obtain ⟨s, start, total⟩ := complete n noProviders
  obtain ⟨xs, last, path, final, silent, bound⟩ := total.execution
  rw [silent] at path
  exact ⟨s,last,_,start,path,bound.time,final⟩

end Examples.NativeOffset
