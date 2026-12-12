import LeanC.Clight.SharedFloat
import Examples.ClightAllocation

/-- Export the same module as the independently compiled program certificate. -/
def main : IO Unit := do
  let result ← IO.Process.run { cmd := "sh", args := #["Clight/check.sh", "--export",
    Examples.ClightAllocation.artifact, LeanC.Clight.modelSource, LeanC.Clight.integerModelSource,
    LeanC.Clight.floatModelSource, LeanC.Clight.objectModelSource] }
  IO.print result
