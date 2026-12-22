import Tests.TestLibcFiles

def main : IO Unit := do
  (← IO.getStdout).write (Tests.LibcBytes.bytes (LeanC.LibcFunction.deliver LeanC.LibcFunction.ready))
