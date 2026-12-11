import LeanC.Clight

open LeanC LeanC.Clight

private abbrev InputScope := ScopedDraft [CInt32Type]
private def count : I32 InputScope := .temp ⟨0, rfl⟩

private def operands : String := String.intercalate "\n" [
  "(* Typed operands emitted by Lean. *)",
  s!"Definition count_expr : expr := {count.toClight}.",
  s!"Definition byte_expr : expr := {(allocationByte count).toClight}.",
  "Definition prog : Clight.program := allocation_program count_expr byte_expr."]

/-- Publish the Clight module only after Rocq checks its target contract. -/
def main : IO Unit := do
  let checked ← IO.Process.run { cmd := "sh", args := #["Clight/check.sh", operands] }
  IO.print checked
