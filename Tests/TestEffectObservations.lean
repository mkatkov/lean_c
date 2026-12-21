import Tests.TestPointerSubstitution
import Tests.TestAllocationContract
import Tests.TestSequenceExtensions

/-! Which observations can a caller require even when two implementations
differ on hidden writes? All positive results use the one source rule. -/
namespace TestEffectObservations
open LeanC LeanC.Contracts

namespace Address
open LeanC.Contracts.Pointer LeanC.Native.Heap
open Examples.WriteThrough Examples.WriteThrough.Effects TestPointerSubstitution

/-- Observe the selected address and the selector the next operand reads. -/
def view (r : Run Data Nat Contents (List Nat)) :=
  (r.result, r.final (array r.input).id 0)

theorem fixed : Determines (spec.permits (fun js j => j ∈ js)) view := by
  intro r t hr ht i _
  change (r.result, r.final (array r.input).id 0) = (t.result,t.final (array t.input).id 0)
  rw [hr.2.1.1,hr.2.1.2,ht.2.1.1,ht.2.1.2,i]

/-- The two checked replacements agree on every selected observation
but disagree on the number of writes for the very same entry. -/
theorem replacements :
    observations view (runs destination) = observations view (runs replacement) ∧
    ¬ Determines (spec.permits (fun js j => j ∈ js)) (fun r => r.history.length) := by
  refine ⟨(original.toHolds.observations_eq fixed).trans
    (other.toHolds.observations_eq fixed).symm,fun count => ?_⟩
  exact (by decide : 1 ≠ 2) (count _ _ (original.toHolds.permitted _ ⟨(1,3),rfl⟩)
    (other.toHolds.permitted _ ⟨(1,3),rfl⟩) rfl rfl)

/-- Arbitrary clauses on these observations transfer in both directions.
Each side still checks the actual expression against the caller budget. -/
theorem extension (q : (Data → Contents → Nat × Option Int → Prop) → Prop) :
    let c := spec.extend (fun rs => q (observations view rs))
    Checks (ctx := cap 23 2) c destination ↔ Checks (ctx := cap 23 2) c replacement :=
  (original.extend_observations_iff fixed q).trans (other.extend_observations_iff fixed q).symm

end Address

namespace Reservation
open LeanC.Clight LeanC.Contracts.Allocation

/-- A fresh allocation or resize determines the entire observation,
even though a refusal can have the same net growth as a grant. -/
theorem fixed {I : Type} (before : I → Option Request) (test : I → Int)
    (d : ScalarDecl) (count : I → Int) (size : I → Nat) (w : StepCost) (m : CellCost) :
    Determines ((spec before test d count size w m).permits writes)
      (fun r => (r.history,r.final.liveCells)) := by
  intro r t hr ht i s
  have granted := fun u (p : (spec before test d count size w m).permits writes u) =>
    show u.result = (if test u.input.1 = 0 then none else some u.initial.nextId) from by
      split
      · rename_i zero
        cases eq : u.result with
        | none => rfl
        | some j => exact ((p.2.1.1.mpr ⟨j,eq⟩) zero).elim
      · rename_i on
        obtain ⟨j,hj⟩ := p.2.1.1.mp on
        exact hj.trans (congrArg some (p.2.1.2.2.1 _ hj).1)
  have known := fun u (p : (spec before test d count size w m).permits writes u) =>
    show u.history = ⟨some ⟨d,count u.input.1⟩,u.result,u.result.bind (fun _ => u.input.2)⟩ from by
      rw [← p.2.2.2.1,← p.2.2.2.2.2.1,← p.2.2.2.2.1]
  refine Prod.ext ?_ ?_
  · change r.history = t.history
    rw [known _ hr,known _ ht,granted _ hr,granted _ ht,i,s]
  · have live := hr.2.1.2.2.2
    rw [i,s] at live
    exact Nat.add_right_cancel (live.trans ht.2.1.2.2.2.symm)

open Examples.NativeAdmission (Input decision requested check count)
open Examples.NativeHeap (element)

/-- The grant and retirement witnessed by a real equal-size resize must
also occur in every substitution checked against its contract. -/
theorem same_size :
    let w := workAt (LeanC.Native.Heap.Usage.resizeWork check
        Examples.NativeResize.old.term count.term element) id
    let m := spaceAt (LeanC.Native.Heap.Usage.resizeSpace check
        Examples.NativeResize.old.term count.term).peak id
    let c := spec (fun _ => some ⟨element,1⟩) decision element (fun i : Input => i.1.val) requested w m
    ∀ rs t k, Holds c writes rs t k →
      ∃ r, rs r ∧ r.final.liveCells = r.initial.liveCells ∧
        reserved r.history = 1 ∧ r.history.retired = r.input.2 := by
  intro w m c rs t k h
  obtain ⟨⟨r,hr,live,amount,retired⟩,_⟩ := TestAllocationContract.equal_size
  have seen : observations (fun x => (x.history,x.final.liveCells)) rs r.input r.initial
      (r.history,r.final.liveCells) := by
    rw [h.observations_eq (fixed _ _ _ _ _ _ _)]
    exact ⟨r,(resize Examples.NativeResize.resize).toHolds.permitted _ hr,rfl,rfl,rfl⟩
  obtain ⟨u,hu,i,s,eq⟩ := seen
  obtain ⟨log,growth⟩ := Prod.mk.inj eq
  exact ⟨u,hu,by rw [growth,live,s],by rw [log,amount],by rw [log,i,retired]⟩

end Reservation

namespace Reads
open LeanC.Contracts.Composition LeanC.Clight LeanC.Contracts.Table
open Examples.CopyIndex TestNestedHistory TestSequenceExtensions.Example

/-- The client sees at most two writes per read, with the same domain,
postcondition, allowed destinations, costs and extensions as before. -/
abbrev summary : TableContract lit := {read with history := fun (r : TableRun lit) => r.history.length ≤ 2}

theorem checked :
    CContext.Satisfies ctx summary Composition.writes one
      (exprTimeCost source) (exprMemCost source) (source.operationCharges none) := by
  have h := verified.checked
  refine ⟨{ h.toHolds with history := ?_ },h.accepted,h.additional⟩
  rintro _ ⟨i,rfl⟩
  exact Nat.le_refl 2

abbrev possible := join pass (Sequence.permitted summary) (fun _ => Sequence.permitted summary)
def view (r : TableRun lit) := (r.result,r.final middle)

private theorem result {r : TableRun lit} (ok : Sequence.permitted summary r) :
    r.result = 0 ∧ r.final = initial := by
  obtain ⟨⟨i,start⟩,⟨j,⟨idx,same⟩,load⟩,_⟩ := ok
  have chosen : j = middle := Fin.ext (Int.ofNat_inj.mp idx)
  have last : r.final = initial := same.trans start
  exact ⟨by rw [load,chosen,last]; rfl,last⟩

theorem fixed : Determines possible view := by
  rintro _ _ ⟨_,y,_,_,hy,_,_,p,rfl⟩ ⟨_,z,_,_,hz,_,_,q,rfl⟩ _ _
  rw [← Option.some.inj (show some y.result = _ from p),
    ← Option.some.inj (show some z.result = _ from q)]
  change (y.result,y.final middle) = (z.result,z.final middle)
  rw [(result hy).1,(result hz).1,(result hy).2,(result hz).2]

theorem ambiguous : ¬ deterministic possible := by
  have silent : Sequence.permitted summary ⟨(),initial,0,initial,[]⟩ := by
    refine ⟨⟨(),rfl⟩,⟨middle,⟨rfl,rfl⟩,rfl⟩,?_,Nat.zero_le _⟩
    intro j no
    cases no
  have actual := checked.toHolds.permitted _ ⟨(),rfl⟩
  have same := (result actual).2
  intro unique
  have eq := unique _ _ ⟨_,_,_,silent,silent,rfl,rfl,rfl,rfl⟩
    ⟨_,_,_,actual,actual,rfl,same.symm,rfl,rfl⟩ rfl rfl
  exact absurd (congrArg (fun r => r.history.length) eq) (by decide)

/-- Even an existence clause about the result and middle cell can be
checked once for the permitted summaries. Joint admission is unchanged. -/
theorem client (q : (Unit → LeanC.Native.Static.Contents lit → Int × Int → Prop) → Prop) :
    CContext.Satisfies ctx (Sequence.spec summary summary [fun rs => q (observations view rs)])
      Composition.writes both pair.time pair.cells pair.charges ↔ q (observations view possible) := by
  have equal := Sequence.exact_observations checked.toHolds checked.toHolds later fixed
  refine (Sequence.satisfies_iff checked checked later _).trans ?_
  simp only [List.mem_singleton,forall_eq,equal]
  exact and_iff_right pair

end Reads
end TestEffectObservations
