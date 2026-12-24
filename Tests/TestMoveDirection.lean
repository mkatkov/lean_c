import LeanC.Contract.MoveDirection
import Tests.TestByteIteration

namespace Tests.MoveDirection
open LeanC LeanC.MoveDirection LeanC.Contracts
open Tests.ArgumentBinding

/-- Include the probe, both possible copies and the composed cost in
the same context. -/
theorem admitted (n : Nat) : Admitted (ByteIteration.linear ByteOffset.scope) n := by
  refine ⟨⟨fun _ => .derive ⟨trivial,?_,?_⟩,⟨trivial,?_⟩,trivial⟩,
    fun b => ByteIteration.admitted b n,⟨trivial,complexity⟩,trivial⟩
  · exact BigO.trans (BigO.const_le_one _ (K := 5) (fun _ => Nat.le_refl _)) (bigO_one_le_poly 1)
  · exact BigO.const_le_one _ (K := 0) (fun _ => Nat.le_refl _)
  · apply SourceRequirement.downward complexity
    intro k
    exact ⟨Nat.le_add_right _ _,Nat.le_trans (Nat.le_max_left _ _) (Nat.le_add_right _ _)⟩

/-- A positive hit, a miss within the same generation, a hit at zero,
equal bytes in another generation and an empty source at one past. -/
theorem choices :
    choose original 1 original 0 2 = true ∧
    choose original 0 original 1 2 = false ∧
    choose original 0 original 0 2 = false ∧
    choose twin 1 original 0 2 = false ∧
    choose original 3 original 3 0 = false := by decide +kernel

theorem selected_run :
    ∃ r, runs data original 1 original 0 2 r ∧ r.initial = data ∧
      backward r.history.1.1 = true ∧
      r.history.1.2 = [0,1] ∧
      r.history.2 = [((original.id,2),3),((original.id,1),7)] ∧
      r.final = ByteTransfer.right.final ∧
      (usage r.history.1.1 r.history.1.2).Fits 56 2 := by
  have checked := construct (dst := original) (start := 1) (by decide) valid frontSlice (admitted 2)
  obtain ⟨r,run,_,init⟩ := checked.covers () data ⟨rfl,valid⟩
  obtain ⟨first,tr,stores⟩ := checked.history _ run
  have dir : backward r.history.1.1 = true := correct first
  refine ⟨r,run,init,dir,?_,stores,(checked.ensures _ run).1,run_usage run⟩
  rw [tr]
  cases e : r.history.1.1 with
  | none => rw [e] at dir; contradiction
  | some pair =>
    rcases pair with ⟨i,⟨⟩⟩
    rw [e,backward,decide_eq_true_eq] at dir
    have eq : i = 1 := Fin.ext (by change i.val = 1; omega)
    rw [eq]
    rfl

/-- A one-past pointer can be passed for an empty extent. There is
no probe, so the equality rule never needs to inspect that pointer. -/
theorem empty_run :
    ∃ r, runs data original 3 original 3 0 r ∧ r.history = ((none,[]),[]) ∧ r.final = data := by
  have checked := construct (dst := original) (start := 3) (by decide) valid emptySlice (admitted 0)
  obtain ⟨r,run,_,_⟩ := checked.covers () data ⟨rfl,valid⟩
  obtain ⟨_,tr,stores⟩ := checked.history _ run
  have miss : r.history.1.1 = none := by
    cases r.history.1.1 with
    | none => rfl
    | some x => exact Fin.elim0 x.1
  rw [miss] at tr
  exact ⟨r,run,Prod.ext (Prod.ext miss tr) stores,
    (checked.ensures _ run).1.trans ByteTransfer.emptyAtEnd.1⟩

theorem invalid_destination (r : Run (Fin 1) (Option Unit) Native.Heap.Contents Unit) :
    ¬ body original 3 original 0 r := by
  rintro ⟨_,i,_,t,_,ptr,_⟩
  have eq := (ptr.unique (.var (by decide))).1
  have lt : i.val < 3 := i.isLt
  omega

example : ¬ Admitted ((ScopedDraft.empty ByteOffset.scope).requiring
    (fun t _ => t.val 2 ≤ 55)) 2 :=
  fun h => (by decide : ¬ 56 ≤ 55) h.accepted.2

end Tests.MoveDirection
