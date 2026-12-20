/- Import every suite so the build checks its proofs. TestProgram is proof-only. -/
import Tests.TestMain
import Tests.TestComplexity
import Tests.TestLiteralsExpr
import Tests.TestCostSpec
import Tests.TestProgram
import Tests.TestAllocation

def runAll (runners : List (IO UInt32)) : IO UInt32 := do
  for runner in runners do
    let code ← runner
    if code != 0 then return code
  return 0

def main : IO UInt32 := do
  runAll [TestMain.test, TestComplexity.test, TestLiteralsExpr.test, TestCostSpec.test,
    TestAllocation.test]
