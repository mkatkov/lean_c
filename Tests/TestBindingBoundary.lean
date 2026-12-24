import Lean.Elab.Command
import Tests.TestBackendBoundary
import Tests.TestRegisteredByte
import Tests.TestRegisteredSearch
import Tests.TestLiveBinding

/-! Both binding experiments and their exact client proofs must load
together without the target semantics or printer. -/
open Lean in
run_cmd do
  for mod in (← getEnv).header.moduleNames do
    if Name.isPrefixOf `CompCert4Lean mod || Name.isPrefixOf `LeanC.Printer mod then
      throwError "Source construction imports {mod}"

namespace Tests.BackendBoundary
open LeanC

/-- Lookup recovers a checked parameterized caller, including its call. -/
theorem registered :
    ∃ p : CProgram.{0}, ProgramMeetsSpec p ∧ ∃ f, programFindFunc p 1 = some f ∧
      f.parameters = LocalByte.formals ∧ f.calls = [ProviderBehavior.site] := by
  let h := LocalByte.substitution.1
  exact ⟨h.program,h.registry.spec,h.definition,h.found,h.stored.2.1,h.stored.2.2.1⟩

/-- Both stored clients retain the actual search call. Its work grows
with the length, and the parameterized caller remains executable. -/
theorem stored_search_caller (use : LocalBinding.PointerUse) :
    let p := LocalSearch.program use
    ProgramMeetsSpec p ∧ ∃ f, programFindFunc p 2 = some f ∧ f.Executable ∧
      f.parameters = Traversal.search.formals ∧ f.calls = [LibcRegister.searchSite] ∧
      LibcRegister.searchSite.declaredTime 1 ≠ LibcRegister.searchSite.declaredTime 0 := by
  have found := LocalSearch.found use
  have spec := LocalSearch.registered use
  exact ⟨spec,_,found,spec.definition found,(LocalSearch.inventory use).1,
    (LocalSearch.inventory use).2.1,by decide +kernel⟩

end Tests.BackendBoundary
