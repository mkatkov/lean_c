import LeanC.Native.Contracts
import Tests.TestContractPropagation

/-! The projection agrees with the actual invocation inside the delivered
read. The two inputs give different loads even though the index is always 1. -/
namespace TestProjectedRead
open LeanC LeanC.Clight LeanC.Native LeanC.Native.Static LeanC.Native.Resource
open LeanC.Contracts.TableRead TestContractPropagation.Example Examples.CopyIndex
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Lib.Maps CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

theorem projection (xi : ExternalCalls) :
    project inputs (WriteHistory.observed ready.admitted slots.length xi (basic.requires ())) =
      loaded copy inputs pick :=
  Native.TableRead.exact_projection (b := copy) (ready := ready.admitted)
    rfl accepted.published allows chooses xi

theorem read (i : Bool) (xi : ExternalCalls) :
    let ge := globalenv (Copy.linked slots.length ready.admitted)
    let init := fun m => Initialized ge (poolId slots.length 0) lit.source m (tempId 0) (inputs i)
    let code := (accepted.prepared.covered (fun _ => 0) .nil).deliver.val
    (∃ m, init m) ∧ ∀ m, init m → ∀ fn k le,
      let start := state.State fn code k empty_env le m
      Total xi ge start fun xs last =>
        (∃ after out, last = .State fn .Sskip k empty_env out after ∧
          HoldsInt out (tempId slots.length) .u16 (if i then 2 else 0)) ∧
        (∀ js, WriteHistory.Nested xi ge lit (tempId 0) xs last js ↔ js = [dst]) := by
  intro ge init code
  obtain ⟨existsMem,run⟩ := accepted.implements (fun _ => 0) .nil standard_tick i xi
  refine ⟨existsMem,fun m live fn k le => ?_⟩
  apply Total.weaken (run _ live fn k le)
  rintro xs last ⟨_,⟨_,after,out,⟨j,rfl⟩,same,done,result,_,log⟩,_⟩
  have eq : (if i then (2 : Int) else 0) = Copy.result copy inputs pick j := by
    have mid := congrFun (show inputs j = inputs i from same) middle
    cases i <;> cases j <;> first | rfl | exact mid.symm
  rw [eq]
  exact ⟨⟨_,_,done,result⟩,log⟩

end TestProjectedRead
