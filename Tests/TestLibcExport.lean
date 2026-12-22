import LeanC.Native.LibraryExport
import Tests.TestLibraryAdmission
import Tests.TestLibcPrinter

/-! An admitted library retains its definitions at shifted identifiers.
The same check rejects the signed-count prototype even though CompCert's
linker and ABI agree on it. -/
namespace TestLibcExport
open LeanC LeanC.Native LeanC.Native.Static LeanC.Native.Resource
open TestLibraryLink.Trial TestLibraryAdmission
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.AST (ident cc_default)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
open CompCert4Lean.Foundation.RocqString.Rocq.Coq.Strings.String (string)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- The helper returning seven is installed at position one in the
library and position four in the combined image. -/
theorem shifted :
    checkedImport shared_binding.linked (poolId 0 4) (.Tfunction [] (intType .s32) cc_default) =
      some ready.fn := by
  apply (both.1.checkedImport_library shared_binding 1 _).trans
  apply (both.1.checkedImport_slot_iff).mpr
  exact ⟨⟨.withComputed seven ready,True.intro,rfl,rfl⟩,ready.signature⟩

theorem dispatch (xi : ExternalCalls) caller k dst le m tr next :
    step1 xi (globalenv shared_binding.linked)
      (.State caller (callCode dst (poolId 0 4) [] (intType .s32) []) k empty_env le m) tr next ↔
      tr = E0 ∧ next = .Callstate (.Internal ready.fn) [] (.Kcall dst caller empty_env le k) m :=
  checkedImport_entry shared_binding.distinct shifted (PTree.gempty _ _) ExactArgs.nil
    xi caller k dst tr next

open TestLibcPrinter

theorem signed_rejected {p : program} {id : ident} {fn : function}
    (unique : ((image p).prog_defs.map Prod.fst).Nodup)
    (visible : id ∈ p.prog_public)
    (here : (id,.Gfun (.Internal fn)) ∈ (image p).prog_defs)
    (impl : type_of_function fn =
      .Tfunction [voidPtr, intType .s32, intType .s64] voidPtr cc_default)
    (name : string) :
    let abi := Ctypes.signature_of_type args voidPtr cc_default
    Ctypes.signature_of_type (Ctypes.type_of_params fn.fn_params) fn.fn_return fn.fn_callconv = abi ∧
    Ctypes.link_fundef (.External (.EF_external name abi) args voidPtr cc_default)
      (.Internal fn) = some (.Internal fn) ∧
    checkedImport p id prototype = none := by
  obtain ⟨abi,linked,diff⟩ := signed_count name fn impl
  exact ⟨abi,linked,checkedImport_mismatch
    ((checkedImport_iff unique).mpr ⟨visible,here,rfl⟩) diff⟩

end TestLibcExport
