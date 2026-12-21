import LeanC.Native.Contract.Resize
import Tests.TestAllocationPreservation

/-! Replacement at equal size keeps the number of live source cells.
The grant still needs a temporary block and copies both bytes of a U16. -/
namespace TestResizeHistory
open LeanC LeanC.Clight LeanC.Native LeanC.Native.Resource LeanC.Native.Heap
open LeanC.Contracts.Allocation LeanC.Native.AllocationHistory
open Examples.NativeAdmission (request response decision)
open Examples.NativeHeap (element)
open TestAllocationPreservation (input)
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

abbrev first : Fin (1 : Int).toNat := ⟨0,by decide⟩

/-- The same prepared resize is run with both replies. The surviving
generation holds the original value in either case. The old generation
loses permissions exactly on a grant. -/
theorem resize (accept : Bool) (xi : ExternalCalls) (fn : function) (k : cont) :
    let i := input accept
    let q := Examples.NativeResize.resize
    ∃ (h t : CHeap scalarTarget) (r : CDynamicMemoryBlock h ⟨element,1⟩),
    ∃ (out : CAllocationResult (.resize r) (request i) (response i) t),
      t.liveCells = h.liveCells ∧
      ∃ ids m le, Heap.Initialized ids m r first 0x1234 ∧
      let start := state.State fn (q.deliver .nil standard_tick).val k empty_env le m
      Total xi allocatorGlobals start fun xs last =>
        Actual xi allocatorGlobals start xs last ∧
        (∀ cap, Fits m xs cap ↔ (if accept then 10 else 0) ≤ cap) ∧
        (if accept then
           Ordered allocatorGlobals m (ids r.id) 2 2 xs ∧
           Dead (memoryOf last) (ids r.id) ∧
           ∃ fresh, out.block? = some fresh ∧
             Heap.Initialized (install ids h.nextId m.nextblock) (memoryOf last) fresh first 0x1234
         else memoryOf last = m ∧ ∀ x ∈ xs, memoryOf x.2 = m) := by
  intro i q
  obtain ⟨h,⟨r⟩⟩ := q.inhabited i
  have ok : ValidContents h (Heap.write (fun _ _ => none) r first 0x1234) :=
    ValidContents.write (@ValidContents.empty h) r first (z := 0x1234)
      (by change IntegerModel.InRange .u16 0x1234; decide)
  obtain ⟨ids,m,le,world,agree,init,link⟩ := q.covered i r @ok
  obtain ⟨t,out⟩ := h.allocate (.resize r) (request i) (response i)
  obtain ⟨checked,run,exec⟩ := AllocationHistory.resize (xi := xi) (fn := fn) (k := k)
    q .nil standard_tick i r world @agree out init (fun _ => link)
  have before : Heap.Initialized ids m r first 0x1234 := agree r first (ite_eq_left ⟨rfl,rfl⟩)
  have equal : t.liveCells = h.liveCells := by
    have live := (checked.ensures _ run).2.2.2
    cases accept
    · exact Nat.add_right_cancel (m := 0) live
    · exact Nat.add_right_cancel (m := 1) live
  refine ⟨h,t,r,out,equal,ids,m,le,before,?_⟩
  apply Total.weaken exec
  rintro xs last ⟨⟨path,⟨_,after,rfl,result⟩,corr,order⟩,_⟩
  change Corresponds h ids m element (observe out) xs _ at corr
  refine ⟨path,?_⟩
  rcases result with ⟨fresh,got,_,_,done⟩ | ⟨absent,_⟩
  · have on : decision i ≠ 0 := (q.decision.agrees i out).mpr ⟨fresh,got⟩
    cases accept with
    | false => exact (on rfl).elim
    | true =>
      have retired : (observe out).retired = some r.id := by unfold observe; erw [got]; rfl
      have amount : reserved (observe out) = 1 := (checked.history _ run).2.2.2.1
      have moved := order r.id retired
      change Ordered _ _ _ 2 (offset element (reserved (observe out))) xs at moved
      rw [amount] at moved
      refine ⟨?_,moved,done.gone,fresh,got,?_⟩
      · intro cap
        rw [corr.1,peak,amount]
        unfold observe
        erw [got]; rfl
      · apply done.agree
        unfold resizedContents
        rw [ite_eq_left (out.fresh_generation got).1,ite_eq_left ⟨rfl,by decide,by decide⟩]
        exact ite_eq_left ⟨rfl,rfl⟩
  · have off : ¬decision i ≠ 0 := by
      intro on
      obtain ⟨_,got⟩ := (q.decision.agrees i out).mp on
      rw [got] at absent; contradiction
    cases accept with
    | true => exact (off (by decide)).elim
    | false =>
      have none' : (observe out).installed = none := by unfold observe; erw [absent]; rfl
      refine ⟨?_,?_⟩
      · intro cap
        rw [corr.1,peak,none']; rfl
      · rcases corr.2.2 with ⟨_,_,same,kept⟩ | grant
        · exact ⟨same,kept⟩
        · rw [grant.1] at none'; contradiction

end TestResizeHistory
