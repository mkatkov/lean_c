import LeanC.Native.Resources

namespace LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (trace E0 Eapp)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Smallstep (starN)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq (Z)
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- A resource author gives the stored value a meaning on a Clight
execution. The meaning may depend on more than one number, for example
peak bytes and bytes retained at exit. The two laws justify automatic
composition. Account for the guard separately before joining branches. -/
structure Law (R : Type) [CResourceType R] [CResource R] where
  holds : R → Nat → state → History → state → Prop
  seq : ∀ (a b : R) (size : Nat) {s xs mid ys t},
    holds a size s xs mid → holds b size mid ys t →
    holds (CResource.seqCombine a b) size s (xs ++ ys) t
  branch : ∀ (a b : R) (size : Nat) {s xs t},
    holds a size s xs t ∨ holds b size s xs t →
    holds (CResource.branchCombine a b) size s xs t

variable {xi : ExternalCalls} {ge : genv} {s : state} {P : History → state → Prop}

/-- Every recorded successor has a real Clight edge from its predecessor. -/
def Actual (xi : ExternalCalls) (ge : genv) : state → History → state → Prop
  | s, [], t => s = t
  | s, (tr,mid) :: xs, t => step1 xi ge s tr mid ∧ Actual xi ge mid xs t

theorem Total.record (run : Total xi ge s P) :
    Total xi ge s (fun xs t => Actual xi ge s xs t ∧ P xs t) := by
  induction run with
  | done post => exact .done ⟨rfl, post⟩
  | step progress _ ih =>
    exact .step progress fun tr t h => (ih tr t h).weaken fun _ _ k => ⟨⟨h,k.1⟩,k.2⟩

/-- A numeric projection is optional. Only projections that bound an
execution measurement can use the asymptotic transfer theorem. -/
theorem envelope {R : Type} [CResourceType R] [CResource R] [HasCost R] {a : R}
    {axis : ResourceAxis} {C : Type} [HasQuantRep axis C]
    (spec : CostSpec R axis C a) (law : Law R) (measure : state → History → state → Nat)
    (sound : ∀ size s xs t, law.holds a size s xs t → measure s xs t ≤ HasCost.cost a size) :
    ∃ c threshold, ∀ size ≥ threshold, ∀ s xs t, law.holds a size s xs t →
      measure s xs t ≤ c * Nat.max (HasQuantRep.rep (axis := axis) (α := C) size) 1 := by
  obtain ⟨c, threshold, bound⟩ := spec.toCostInClass
  exact ⟨c, threshold, fun size large s xs t h => Nat.le_trans (sound size s xs t h) (bound size large)⟩

def transitions : Law StepCost where
  holds a size _ xs _ := xs.length ≤ a.val size
  seq _ _ _ := by
    intro _ _ _ _ _ left right
    rw [List.length_append]
    exact Nat.add_le_add left right
  branch a b size := by
    intro _ _ _ side
    change _ ≤ Nat.max (a.val size) (b.val size) + 1
    cases side with
    | inl h => exact Nat.le_succ_of_le (Nat.le_trans h (Nat.le_max_left _ _))
    | inr h => exact Nat.le_succ_of_le (Nat.le_trans h (Nat.le_max_right _ _))

/-- CellCost's max rule applies to fragments returning all new storage. -/
def temporaryBytes : Law CellCost where
  holds a size s xs t := Budget s xs t xs.length (a.val size) 0
  seq a b size := by
    intro s xs mid ys t left right
    have h := left.seq right
    rw [Nat.zero_add, ← List.length_append] at h
    exact h
  branch a b size := by
    intro _ _ _ side
    cases side with
    | inl h => exact h.relax (Nat.le_refl _) (Nat.le_max_left _ _) (Nat.le_refl _)
    | inr h => exact h.relax (Nat.le_refl _) (Nat.le_max_right _ _) (Nat.le_refl _)

/-- Cell counts use bytes as the unit. Keep the amount surviving return
when a subsequent operation can observe it. -/
structure Storage where
  peak : CellCost
  retained : CellCost

instance : CResourceType Storage where isResourceType := True
instance : HasCost Storage where cost a := a.peak.val
instance : CResource Storage where
  zero := ⟨CResource.zero, CResource.zero⟩
  seqCombine a b :=
    ⟨⟨fun n => max (a.peak.val n) (a.retained.val n + b.peak.val n)⟩,
     ⟨fun n => a.retained.val n + b.retained.val n⟩⟩
  branchCombine a b := ⟨CResource.branchCombine a.peak b.peak,
    CResource.branchCombine a.retained b.retained⟩

def storage : Law Storage where
  holds a size s xs t := Budget s xs t xs.length (a.peak.val size) (a.retained.val size)
  seq _ _ _ := by
    intro s xs mid ys t left right
    have h := left.seq right
    rw [← List.length_append] at h
    exact h
  branch _ _ _ := by
    intro _ _ _ side
    cases side with
    | inl h => exact h.relax (Nat.le_refl _) (Nat.le_max_left _ _) (Nat.le_max_left _ _)
    | inr h => exact h.relax (Nat.le_refl _) (Nat.le_max_right _ _) (Nat.le_max_right _ _)

end LeanC.Native.Resource
