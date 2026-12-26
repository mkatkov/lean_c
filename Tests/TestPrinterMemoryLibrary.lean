import LeanC.Printer.MemoryLibrary

/-! Run with `lake env lean --run Tests/TestPrinterMemoryLibrary.lean`
to write the recovered library file to standard output. -/
namespace TestPrinterMemoryLibrary
open LeanC.MemoryLibrary LeanC.Printer.Library

-- Require the complete image and valid UTF-8. Unknown names and a
-- changed read-only qualifier must fail during binding.
#guard (readC (bytes ++ "extra".toUTF8)).isNone
#guard (readC (bytes ++ ⟨#[255]⟩)).isNone
#guard (readC (text.replace "leanc_memmove(t1" "leanc_missing(t1").toUTF8).isNone
#guard (readC (text.replace "const void *p1" "void *p1").toUTF8).isNone

-- Both a changed operand and a call to a different provider with
-- the same prototype must survive decoding as changed executable code.
private def changed (before after : String) : Bool :=
  let other := text.replace before after
  other != text && ((readC other.toUTF8).bind render) == some other

#guard changed "t3 = 0;" "t3 = 1;"
#guard changed "leanc_memmove(t1" "leanc_memcpy(t1"

end TestPrinterMemoryLibrary

def main : IO Unit := do
  (← IO.getStdout).write LeanC.MemoryLibrary.bytes
