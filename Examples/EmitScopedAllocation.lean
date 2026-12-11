import Examples.ScopedAllocation

/-- Print the translation unit paired with its kernel-checked specification. -/
def main : IO Unit := IO.print Examples.ScopedAllocation.artifact.val
