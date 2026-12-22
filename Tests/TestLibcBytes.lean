import Tests.TestLibcFiles

def main : IO Unit := do
  (← IO.getStdout).write (Tests.LibcBytes.bytes (Tests.LibcFunction.deliver Tests.LibcFunction.ready))
