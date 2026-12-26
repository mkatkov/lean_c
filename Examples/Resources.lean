import LeanC.TypeClasses
import LeanC.Context
import LeanC.Complexity.BigO
import LeanC.Complexity.Growth
import LeanC.Complexity.Quant
import LeanC.Complexity.Bridge

/-!
# Example resources — NOT core library

These live under `Examples/`, not `LeanC/`: `Context` defines only the
generic mechanism (`CResourceType` marker, `CResource` ops, `HasCost`
extraction, type-keyed `RStore` + `CContext` get/set). Each resource below
is a new type + instances in this file — zero edits to `LeanC/Context.lean`.

Combining uses instances: `seqCombine` for sequencing,
`branchCombine` for branching/loop joins. Membership in a complexity
class is `costInClass` (`Complexity/Bridge.lean`): `BigO (cost v) rep`.
Preservation lemmas below (`time_seq_preserves`, …) are the per-resource
composition rules — each is one `BigO.add` / `BigO.max_bound` application,
so sequencing time adds and memory maxes WITHOUT a hardwired
`ResourceBound` pair in core.
-/

namespace LeanC

/-- Example: time as asymptotic cost function. -/
structure TimeCost where
  val : Nat → Nat

instance : CResourceType TimeCost where
  isResourceType := True

instance : CResource TimeCost where
  zero := ⟨fun _ => 0⟩
  seqCombine a b := ⟨fun n => a.val n + b.val n⟩
  branchCombine a b := ⟨fun n => Nat.max (a.val n) (b.val n) + 1⟩
  merge a b := ⟨fun n => Nat.max (a.val n) (b.val n)⟩

instance : HasCost TimeCost where
  supports axis := axis == .time
  cost := (·.val)

/-- Example: memory as high-water mark. -/
structure MemCost where
  val : Nat → Nat

instance : CResourceType MemCost where
  isResourceType := True

instance : CResource MemCost where
  zero := ⟨fun _ => 0⟩
  seqCombine a b := ⟨fun n => Nat.max (a.val n) (b.val n)⟩
  branchCombine a b := ⟨fun n => Nat.max (a.val n) (b.val n)⟩

instance : HasCost MemCost where
  supports axis := axis == .memory
  cost := (·.val)

/-- Example: energy (new resource without touching core). -/
structure EnergyCost where
  val : Nat → Nat

instance : CResourceType EnergyCost where
  isResourceType := True

instance : CResource EnergyCost where
  zero := ⟨fun _ => 0⟩
  seqCombine a b := ⟨fun n => a.val n + b.val n⟩
  branchCombine a b := ⟨fun n => Nat.max (a.val n) (b.val n)⟩

instance : HasCost EnergyCost where
  supports axis := axis == .time
  cost := (·.val)

/-- Example: embedded exact count. -/
structure ExactCount where
  val : Nat

instance : CResourceType ExactCount where
  isResourceType := True

instance : CResource ExactCount where
  zero := ⟨0⟩
  seqCombine a b := ⟨a.val + b.val⟩
  branchCombine a b := ⟨Nat.max a.val b.val⟩

instance : HasCost ExactCount where
  supports _ := true
  cost := fun e _ => e.val

/-! ## Bridge: `seqCombine`/`branchCombine` preserve `BigO` envelopes.

Each lemma below IS the composition rule for its resource: sequencing
time adds (`BigO.add`), branching / memory maxes (`BigO.max_bound`),
the time-branch guard `+1` chains `max_bound` then `add` with `refl 1`
(same shape as `branch_bound_max_time` in the old paired design, now
per-resource so core stays generic). -/

/-- Time sequencing adds envelopes. -/
theorem time_seq_preserves {a b : TimeCost} {ga gb : Nat → Nat}
    (ha : BigO a.val ga) (hb : BigO b.val gb) :
    BigO (CResource.seqCombine a b).val (fun n => ga n + gb n) :=
  BigO.add ha hb

/-- Time branching maxes envelopes, guard `+1` sequenced after. -/
theorem time_branch_preserves {a b : TimeCost} {ga gb : Nat → Nat}
    (ha : BigO a.val ga) (hb : BigO b.val gb) :
    BigO (CResource.branchCombine a b).val
      (fun n => Nat.max (ga n) (gb n) + 1) := by
  have hmax : BigO (fun n => Nat.max (a.val n) (b.val n))
      (fun n => Nat.max (ga n) (gb n)) :=
    BigO.max_bound ha hb
  have hone : BigO (fun _ : Nat => 1) (fun _ : Nat => 1) := BigO.refl _
  have hadd := BigO.add hmax hone
  simpa [CResource.branchCombine] using hadd

/-- Memory sequencing takes the high-water mark (max). -/
theorem mem_seq_preserves {a b : MemCost} {ga gb : Nat → Nat}
    (ha : BigO a.val ga) (hb : BigO b.val gb) :
    BigO (CResource.seqCombine a b).val
      (fun n => Nat.max (ga n) (gb n)) :=
  BigO.max_bound ha hb

/-- Memory branching takes the max (guard allocates nothing). -/
theorem mem_branch_preserves {a b : MemCost} {ga gb : Nat → Nat}
    (ha : BigO a.val ga) (hb : BigO b.val gb) :
    BigO (CResource.branchCombine a b).val
      (fun n => Nat.max (ga n) (gb n)) :=
  BigO.max_bound ha hb

/-- Energy sequencing adds (same shape as time: `seqCombine` is `+`). -/
theorem energy_seq_preserves {a b : EnergyCost} {ga gb : Nat → Nat}
    (ha : BigO a.val ga) (hb : BigO b.val gb) :
    BigO (CResource.seqCombine a b).val (fun n => ga n + gb n) :=
  BigO.add ha hb

/-- Energy branching maxes (guard draws nothing extra). -/
theorem energy_branch_preserves {a b : EnergyCost} {ga gb : Nat → Nat}
    (ha : BigO a.val ga) (hb : BigO b.val gb) :
    BigO (CResource.branchCombine a b).val
      (fun n => Nat.max (ga n) (gb n)) :=
  BigO.max_bound ha hb

/-- Exact-count sequencing adds constant counts. `HasCost` extracts
`fun _ => val`, so this is one `BigO.add` on constant functions. -/
theorem exact_seq_preserves {a b : ExactCount} {ga gb : Nat → Nat}
    (ha : BigO (fun _ : Nat => a.val) ga)
    (hb : BigO (fun _ : Nat => b.val) gb) :
    BigO (HasCost.cost (CResource.seqCombine a b))
      (fun n => ga n + gb n) :=
  BigO.add ha hb

/-- Exact-count branching maxes constant counts. -/
theorem exact_branch_preserves {a b : ExactCount} {ga gb : Nat → Nat}
    (ha : BigO (fun _ : Nat => a.val) ga)
    (hb : BigO (fun _ : Nat => b.val) gb) :
    BigO (HasCost.cost (CResource.branchCombine a b))
      (fun n => Nat.max (ga n) (gb n)) :=
  BigO.max_bound ha hb

/-- `zero` costs nothing pointwise. -/
theorem time_zero_val : (CResource.zero (R := TimeCost)).val = gZero := rfl
theorem mem_zero_val : (CResource.zero (R := MemCost)).val = gZero := rfl
theorem energy_zero_val : (CResource.zero (R := EnergyCost)).val = gZero := rfl

/-- `zero` values are `Zero`-exact (`costInZero`, not `costInClass` — see
`Bridge`: `Zero` has no rep). -/
theorem time_zero_in_zero : costInZero TimeCost (CResource.zero (R := TimeCost)) :=
  time_zero_val

theorem mem_zero_in_zero : costInZero MemCost (CResource.zero (R := MemCost)) :=
  mem_zero_val

theorem energy_zero_in_zero :
    costInZero EnergyCost (CResource.zero (R := EnergyCost)) :=
  energy_zero_val

theorem exact_zero_in_zero :
    costInZero ExactCount (CResource.zero (R := ExactCount)) := rfl

/-- `Zero`-exact promotes to `O1` (via `Bridge.costInZero_to_o1_*`). -/
theorem time_zero_in_o1 :
    costInClass (axis := .time) TimeCost TimeComplexity_O1
      (CResource.zero (R := TimeCost)) :=
  costInZero_to_o1_time time_zero_in_zero

/-- Constant-`1` time is `O1` but NOT `Zero`-exact: the value-level
regression for the `BigO g1 gZero` collapse. If `Zero` were
`BigO`-based, this would wrongly classify as `Zero`. -/
theorem not_costInZero_time_one :
    ¬ costInZero TimeCost (⟨fun _ => 1⟩ : TimeCost) := by
  intro h
  have h0 := congrFun h 0
  simp [gZero] at h0

theorem not_costInZero_mem_one :
    ¬ costInZero MemCost (⟨fun _ => 1⟩ : MemCost) := by
  intro h
  have h0 := congrFun h 0
  simp [gZero] at h0

/-- Constant time values are `O1` (`≤ K` folds via `const_le_one`). -/
theorem time_const_in_o1 (K : Nat) :
    costInClass (axis := .time) TimeCost TimeComplexity_O1 ⟨fun _ => K⟩ :=
  BigO.const_le_one _ (fun _ => Nat.le_refl _)

/-- Constant memory values are `O1`. -/
theorem mem_const_in_o1 (K : Nat) :
    costInClass (axis := .memory) MemCost MemoryComplexity_O1 ⟨fun _ => K⟩ :=
  BigO.const_le_one _ (fun _ => Nat.le_refl _)

/-- Constant energy values are `O1` (classified on the time axis: the
envelope is about the cost function shape, not the resource kind). -/
theorem energy_const_in_o1 (K : Nat) :
    costInClass (axis := .time) EnergyCost TimeComplexity_O1 ⟨fun _ => K⟩ :=
  BigO.const_le_one _ (fun _ => Nat.le_refl _)

/-- Constant exact counts are `O1` on either axis. -/
theorem exact_const_in_o1_time (K : Nat) :
    costInClass (axis := .time) ExactCount TimeComplexity_O1 ⟨K⟩ :=
  BigO.const_le_one _ (fun _ => Nat.le_refl _)

theorem exact_const_in_o1_mem (K : Nat) :
    costInClass (axis := .memory) ExactCount MemoryComplexity_O1 ⟨K⟩ :=
  BigO.const_le_one _ (fun _ => Nat.le_refl _)

/-- `O1 + O1 = O1` for time sequencing (const folding): two constant
fragments sequence inside `O1`. -/
theorem time_seq_o1 (K₁ K₂ : Nat) :
    costInClass (axis := .time) TimeCost TimeComplexity_O1
      (CResource.seqCombine ⟨fun _ => K₁⟩ ⟨fun _ => K₂⟩) := by
  show BigO _ g1
  have h : BigO (fun n => K₁ + K₂) g1 :=
    BigO.const_le_one _ (fun _ => Nat.le_refl _)
  exact h

/-- Branching two `O1` times stays `O1` (`max 1 1 + 1 = 2 =O 1`). -/
theorem time_branch_o1 :
    costInClass (axis := .time) TimeCost TimeComplexity_O1
      (CResource.branchCombine ⟨fun _ => 1⟩ ⟨fun _ => 1⟩) := by
  show BigO _ g1
  have h : BigO (fun _ : Nat => Nat.max 1 1 + 1) g1 :=
    BigO.const_le_one _ (K := 2) (fun _ => by decide)
  exact h

end LeanC

namespace Examples.NativeResources
open LeanC

/-- An extension lives entirely in this client. -/
structure EventLimit where
  count : Nat

instance : CResourceType EventLimit where isResourceType := True
instance : CResource EventLimit where
  zero := ⟨0⟩
  seqCombine a b := ⟨a.count + b.count⟩
  branchCombine a b := ⟨max a.count b.count⟩

end Examples.NativeResources
