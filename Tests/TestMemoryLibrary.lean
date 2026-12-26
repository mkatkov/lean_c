import LeanC.Printer.MemoryDelivery

namespace Tests.MemoryLibrary
open LeanC LeanC.MemoryLibrary LeanC.Native
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- Even the complete prototype cannot distinguish the two transfers. -/
example : Writer.prototype .copy = Writer.prototype .move := rfl

theorem different : writeFn .move ≠ writeFn .copy := by
  intro eq
  have bad := congrArg function.fn_body eq
  cases bad

example (p : program) (valid : Verified p) :
    checkedImport p (key 4) (Writer.prototype .copy) ≠ some (writeFn .copy) := by
  intro swapped
  exact different (Option.some.inj ((valid.providers.writers .move).1.symm.trans swapped))

example : ¬ callResolves declarations 3 RecordClient.moveSite.signature
    RecordClient.moveSite.declaredTime RecordClient.moveSite.declaredMem := by
  rintro ⟨f,h,_,time,_⟩
  cases programFindFunc_unique (writerAt .copy) h
  have bad : 3 = 7 := congrFun time 0
  contradiction

end Tests.MemoryLibrary
