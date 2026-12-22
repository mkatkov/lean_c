import Tests.TestLibcFiles

def main : IO Unit := do
  (← IO.getStdout).write (Tests.LibcMemcmpBytes.bytes (LeanC.LibcMemcmp.deliver LeanC.LibcDifference.ready))
