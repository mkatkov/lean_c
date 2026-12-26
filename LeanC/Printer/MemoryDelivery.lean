import LeanC.Native.MemoryDelivery
import LeanC.Printer.MemoryLibrary

namespace LeanC.MemoryLibrary
open LeanC.Printer.Library
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- The supported input is this registered library with the admitted
client. The coverage predicate uses no facts about the printer or reader. -/
def Printable (p : program) : Prop := p = image

structure Verified (p : program) : Prop where
  source : SourceVerified
  linked : p = link source
  providers : Exports p
  clientCall : Consumes p client
  sourceRun : Refines p

theorem verified : Verified image :=
  ⟨sourceVerified,rfl,exports,exports.consumes,exports.refines⟩

/-- Preservation for the actual UTF-8 payload, including progress,
frame guarantees and resource bounds of all six exported definitions. -/
theorem delivery : render image = some text ∧ readC text.toUTF8 = some image ∧ Verified image :=
  ⟨emitted,recovered,verified⟩

theorem coverage {p : program} (ok : Printable p) :
    ∃ output q, render p = some output ∧ readC output.toUTF8 = some q ∧ Verified q := by
  cases ok
  exact ⟨text,image,delivery⟩

end LeanC.MemoryLibrary
