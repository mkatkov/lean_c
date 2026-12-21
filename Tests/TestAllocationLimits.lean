import Tests.TestStorageComposition
import LeanC.Native.AllocationConstruction

/-! The source constructors reject insufficient limits before delivery.
Sufficient limits preserve the original statements and execution proofs. -/
namespace TestAllocationLimits
open TestStorageComposition Examples.NativeAdmission Examples.NativeResize LeanC.Native.Resource
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

theorem same_statement :
    (((fresh_iff 3).mpr (Nat.le_refl _)).deliver .nil).val = (fresh.deliver .nil).val := rfl

theorem same_resize :
    (((both_iff 4 (fun n => n + 2*n + 1)).mpr ⟨Nat.le_refl _, fun _ => Nat.le_refl _⟩).deliver .nil).val =
      (resize.deliver .nil).val := rfl

theorem same_release :
    (((release_iff 1).mpr (Nat.le_refl _)).deliver .nil).val = (release.deliver .nil).val := rfl

end TestAllocationLimits
