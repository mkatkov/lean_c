import Tests.TestByteLowering
import Tests.TestRegisteredByte
import Tests.TestProviderCaller
import LeanC.Native.LibraryExport

/-! Resolve the caller and its provider in one initialized Clight image.
This is a library invocation with two byte arguments. The main field
alone supplies no proof of hosted C startup. -/
namespace Tests.LocalByte
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Contracts
open LeanC.Native LeanC.Native.Resource LeanC.Native.Parameters LeanC.Native.IntegerCall
open LeanC.Native.Aggregate
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.AST (cc_default)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof
open TestImportBindings (Pair)
open Tests.ProviderBehavior (params byte)

abbrev providerId := Static.poolId 0 0
abbrev callerId := Static.poolId 0 1
def providerType := Ctypes.type.Tfunction (params.map scalarExprType) (scalarExprType byte) cc_default
def callerType := Ctypes.type.Tfunction (params.map scalarExprType) (intType .s32) cc_default

variable {out : Byte → Int} {right : Bool} {use : Consumer right out}
    {c : Scalar.Spec params byte} {t m cap : Nat}

/-- Two U8 parameters in both frames. The step and byte bounds are
target guarantees, separate from the source work and cell charges. -/
def ReturnsByteCall (p : program) (fn : function) (initial : mem) (xs : Pair) (z : Int) :=
  ∀ (xi : ExternalCalls) (n : Nat),
    Returns standard (costs ⟨fun _ => 11⟩ ⟨fun _ => 4⟩ CResource.zero) n xi
      (globalenv p) (.Internal fn) (actuals (frameBindings id xs 0)) initial
      (fun tr v final => tr = E0 ∧ v = intValue .s32 z ∧
        Mem.unchanged_on (fun b _ => Mem.valid_block initial b) initial final)

namespace Checked

variable (checked : Checked right use c t m cap)

/-- Source slots, target symbols, and full types are checked in the
ordinary linked image. Both definitions come from the source registry. -/
theorem exports :
    let p := checked.registry.linked
    checkedImport p providerId providerType = some (providerCode right).val ∧
    checkedImport p callerId callerType = some ((binding right use c).lower checked.prepared) :=
  ⟨checked.registry.checkedImport_return (.scalar (TestImportBindings.projection right)
      (TestImportBindings.verifiedPair right).prepared) checked.providerFound,
    checked.registry.checkedImport_binding _ checked.prepared checked.found⟩

/-- The signatures share both argument types. Each wrong result type fails
the public lookup, even with both symbols present. -/
theorem swapped :
    let p := checked.registry.linked
    checkedImport p providerId callerType = none ∧
    checkedImport p callerId providerType = none :=
  ⟨checkedImport_mismatch checked.exports.1 (by intro h; cases h),
    checkedImport_mismatch checked.exports.2 (by intro h; cases h)⟩

/-- The caller and provider really resolve in the same initialized image.
The result contract holds on every byte pair and every allowed execution
of the caller reached through its public export. -/
theorem linkedEntry :
    let p := checked.registry.linked
    let ge := globalenv p
    (Static.image p).prog_defs.map Prod.fst = [providerId, callerId] ∧
    ((Static.image p).prog_defs.map Prod.fst).Nodup ∧
    Resolves ge empty_env providerId (.Internal (providerCode right).val)
      (params.map scalarExprType) (scalarExprType byte) ∧
    ∃ initial fn, Genv.init_mem (Static.image p) = some initial ∧
      checkedImport p callerId callerType = some fn ∧
      Resolves ge empty_env callerId (.Internal fn) (params.map scalarExprType) (intType .s32) ∧
      ∀ (xs : Pair), ∃ z, eval right use xs = some z ∧ (spec right use c).ensures xs () z () ∧
        ReturnsByteCall p fn initial xs z := by
  obtain ⟨initial,init⟩ := checked.registry.memory
  obtain ⟨entry,provider,run⟩ :=
    checked.registry.bindingAt (binding right use c) checked.prepared checked.found
  refine ⟨?_,checked.registry.distinct,provider,initial,_,init,checked.exports.2,entry,?_⟩
  · change (List.ofFn (fun i : Fin 2 => (Static.poolId 0 i, _))).map Prod.fst = _
    simp only [List.map_ofFn,Function.comp_def]
    rfl
  intro xs
  exact ⟨_,eval_eq right use xs,(run xs).1,(run xs).2 initial⟩

end Checked

theorem acceptsEither (right : Bool) : Checked right twice ProviderBehavior.either 11 5 3 :=
  (checked_iff right _).mpr (ProviderBehavior.allowsEither right)

/-- Holding the required behavior and actual caller definition fixed,
the same public entry on (1,2) returns 2 in the first image and 4 in
the second. Requiring the first projection rejects the second provider. -/
theorem linkedSubstitution :
    let left := (acceptsEither false).registry.linked
    let right := (acceptsEither true).registry.linked
    ¬ Checked true twice ProviderBehavior.promise 11 5 3 ∧
    ∃ fn m₁ m₂, checkedImport left callerId callerType = some fn ∧
      checkedImport right callerId callerType = some fn ∧
      Genv.init_mem (Static.image left) = some m₁ ∧
      Genv.init_mem (Static.image right) = some m₂ ∧
      ReturnsByteCall left fn m₁ TestImportBindings.distinct 2 ∧
      ReturnsByteCall right fn m₂ TestImportBindings.distinct 4 := by
  obtain ⟨_,_,_,m₁,f,init₁,found₁,_,run₁⟩ := (acceptsEither false).linkedEntry
  obtain ⟨_,_,_,m₂,g,init₂,found₂,_,run₂⟩ := (acceptsEither true).linkedEntry
  have same : f = g := Option.some.inj (found₁.symm.trans
    ((acceptsEither false).exports.2.trans ((acceptsEither true).exports.2.symm.trans found₂)))
  subst g
  obtain ⟨x,left,_,first⟩ := run₁ TestImportBindings.distinct
  obtain ⟨y,right,_,second⟩ := run₂ TestImportBindings.distinct
  obtain rfl := Option.some.inj (left.symm.trans examples.1)
  obtain rfl := Option.some.inj (right.symm.trans examples.2.1)
  exact ⟨substitution.2.1,f,m₁,m₂,found₁,found₂,init₁,init₂,first,second⟩

end Tests.LocalByte
