import LeanC.Contract.Allocation
import Examples.SourceAllocation

namespace TestAllocationContract
open LeanC LeanC.Clight LeanC.Native LeanC.Native.Heap LeanC.Contracts.Allocation
open Examples.NativeAdmission (Input decision response)
open Examples.NativeHeap (element)

/-- The admitted scalar resize can replace one cell by one cell. The
initial and final live counts agree, yet a zero reservation cap fails. -/
theorem equal_size :
    let behavior := runs (fun _ => some ⟨element,1⟩) element (fun i : Input => i.1.val) response
    (∃ r, behavior r ∧ r.final.liveCells = r.initial.liveCells ∧
      reserved r.history = 1 ∧ r.history.retired = r.input.2) ∧
    ¬ cap (fun _ => 0) behavior := by
  intro behavior
  have checked := resize Examples.NativeResize.resize
  let i : Input := ⟨⟨1,by decide⟩,⟨1,by decide⟩⟩
  obtain ⟨h,⟨ref⟩⟩ := Examples.NativeResize.resize.inhabited i
  obtain ⟨r,run,input,_⟩ := checked.covers (i,some ref.id) h ⟨.resize ref,rfl,rfl⟩
  have live := (checked.ensures r run).2.2.2
  rw [input] at live
  have amount := (checked.history r run).2.2.2.1
  rw [input] at amount
  have one : reserved r.history = 1 := amount
  obtain ⟨j,grant⟩ := (checked.ensures r run).1.mp (by rw [input]; exact (by decide : (1 : Int) ≠ 0))
  refine ⟨⟨r,run,Nat.add_right_cancel (m := 1) live,one,?_⟩,?_⟩
  · rw [(checked.history r run).2.2.1,grant]; rfl
  · exact fun banned => (by decide : ¬ 1 ≤ 0) (one ▸ banned r run)

end TestAllocationContract
