import Tests.TestLibcFiles

def main : IO Unit := do
  (← IO.getStdout).write (Tests.LibcMemcmpBytes.bytes (Tests.LibcMemcmp.deliver Tests.LibcDifference.ready))
