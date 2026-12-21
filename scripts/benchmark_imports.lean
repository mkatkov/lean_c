import Tests.TestImportMaterialization

/-!
    lake build +Tests.TestImportMaterialization
    lake env lean --run scripts/benchmark_imports.lean 0 2 10 50 100 200

Time executable source construction and Clight delivery in the Lean interpreter.
Measurements exclude elaborating proofs, importing modules and running Clight.
Source inspection forces the result, costs and call inventory. After delivery
we read the actual main and compare its targets in evaluation order.
-/
open LeanC TestImportBuilder TestImportProviders
open LeanC.Native.Static (poolId)
open LeanC.CExpr.ComputesScalar (directCalls)
open CompCert4Lean.Cfrontend.Clight

private def benchmark (depth : Nat) : IO Unit := do
  let keys := List.ofFn fun i : Fin depth => decide (i.val % 2 = 1)
  let start ← IO.monoNanosNow
  let client := build false true keys
  let built ← IO.monoNanosNow
  let (result, work, cells, slots) :=
    (client.x (), CFunc.returnWork client.e 0, exprMemFn client.e 0,
      (exprCalls client.e).map CallSite.slot)
  let seen ← IO.monoNanosNow
  unless result == 1 && work ≤ 3 + 4 * depth && cells ≤ 1 && slots == keys.map position do
    throw <| IO.userError s!"Unexpected source at depth {depth}"
  let lowering ← IO.monoNanosNow
  let code := client.deliver.val
  let lowered ← IO.monoNanosNow
  let some (_, .Gfun (.Internal entry)) := code.prog_defs.find? (fun d => d.1 == code.prog_main)
    | throw <| IO.userError "Missing internal main"
  let some ids := directCalls entry.fn_body
    | throw <| IO.userError "Unexpected Clight statement"
  unless code.prog_defs.length == 3 && ids == slots.reverse.map (poolId 0) &&
      entry.fn_temps.length == depth do
    throw <| IO.userError s!"Unexpected Clight image at depth {depth}"
  IO.println s!"{depth},{work},{cells},{code.prog_defs.length},{ids.length},{entry.fn_temps.length},{built-start},{seen-built},{lowered-lowering}"

def main (args : List String) : IO Unit := do
  IO.println "depth,work,cells,definitions,calls,temps,build_ns,inspect_source_ns,lower_ns"
  for arg in args do
    let some depth := arg.toNat? | throw <| IO.userError s!"Expected a depth, got {arg}"
    benchmark depth
