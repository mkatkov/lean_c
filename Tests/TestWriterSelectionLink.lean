import Tests.TestEffectfulFunction
import Tests.TestWriterSelection

namespace Tests.WriterSelection
open LeanC LeanC.Native.Heap Tests.EffectfulComposition

theorem library : image.LibraryRegistry :=
  libraryFor chosen rfl admitted registered

theorem linked : Observed library :=
  linkedWith library chosen rfl admitted rfl

/-- The provider expression changes in the delivered function. Both
callers lower to the identical code and use the identical target budget. -/
theorem substitution :
    nine.implementation ≠ WriteThrough.implementation byte ∧
    alternate.lower admitted = client.lower ready ∧ alternate.cost = client.cost ∧
    Observed EffectfulComposition.library ∧ Observed library := by
  refine ⟨?_,rfl,rfl,EffectfulComposition.linked,linked⟩
  intro same
  cases same

end Tests.WriterSelection
