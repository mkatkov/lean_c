import LeanC.Printer.MemoryLibrary

/-! Check the checked-in C file independently of the emission command.
The generator must also run when the file needs regeneration. -/
namespace TestPrinterMemorySnapshot
open LeanC.MemoryLibrary LeanC.Printer.Library
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def source := include_str "../Examples/MemoryLibrary.c"

set_option maxRecDepth 24000 in
theorem exact_bytes : source.toUTF8 = bytes := by rfl

theorem checked_file : readC source.toUTF8 = some image := by
  rw [exact_bytes,recovered]

end TestPrinterMemorySnapshot
