import LeanC.Printer.LibraryReader
import LeanC.Native.MemoryLibrary

/-! Emit exactly the linked image, with its five public providers and
the separately admitted client. The coverage claim is for this image.
The reader models a restricted C11 LP64 front end with register locals.
See LibraryReader for the assumptions on preprocessing and translation. -/
namespace LeanC.MemoryLibrary
open LeanC.Printer.Library
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

theorem printable : (render image).isSome = true := by rfl

def text : String := (render image).get printable

def bytes : ByteArray := text.toUTF8

theorem emitted : render image = some text := (Option.some_get printable).symm

set_option maxRecDepth 24000 in
set_option maxHeartbeats 2000000 in
/-- The kernel evaluates the reader on the actual output. Equality
includes all temporaries, calls, bindings and the designated symbol. -/
theorem recovered : readC bytes = some image := by
  rw [bytes,read_utf8]
  rfl

/-- Any property of this linked Clight image transfers to the program
read from the emitted file, including exact transition bounds. -/
theorem preserves {G : program → Prop} (verified : G image) :
    ∃ p, readC bytes = some p ∧ G p := ⟨image,recovered,verified⟩

end LeanC.MemoryLibrary
