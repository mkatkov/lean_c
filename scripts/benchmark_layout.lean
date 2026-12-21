import Tests.TestImportMaterialization
import Tests.TestLayoutScaling

/-!
    lake build +Tests.TestImportMaterialization +Tests.TestLayoutScaling
    lake env lean --run scripts/benchmark_layout.lean 0 10 100 200 400 800 1000

After a warmup, repeat sizes for timing medians. A row compares two requests independently. 'layout' requests only the existing
frame declarations (the emitter closure is built but never invoked). 'function'
requests the whole prepared Clight entry, including another layout. The source,
registry and proofs are outside both measurements. The control measures a
constant result. Each input n gives n+1 calls, either nested unary applications
or a wide application with n direct calls as operands.

IO.getNumHeartbeats counts small allocations on the current thread. Bytes and
peak residency are outside the measurement. The append column models the sum
of left operand lengths in frames ++ [.temp r]. At depth n+1 those lengths are
0 through n. The wide call appends to n declarations once. Its n direct calls
each use a single declaration. The model is independent of allocator reuse.
-/
open LeanC LeanC.CExpr.ComputesScalar LeanC.Native.Static TestLayoutScaling
open CompCert4Lean.Cfrontend.Clight

@[noinline] private def sample {α : Type} (f : Unit → α) : IO (α × Nat × Nat) := do
  let h ← IO.getNumHeartbeats
  let t ← IO.monoNanosNow
  let x := f ()
  let elapsed := (← IO.monoNanosNow) - t
  let alloc := (← IO.getNumHeartbeats) - h
  return (x,elapsed,alloc)

private def run {scope} {ctx : ScopedDraft scope} {x : Unit → Int}
    {e : CExpr (ScopedDraft scope) CInt32Type} (tree : CExpr.ComputesInt ctx .s32 x e)
    (proof : tree.Prepared) (shape : String) (n copies : Nat) (slots : List Nat) : IO Unit := do
  let (width,t,h) ← sample fun _ => tree.slots.length
  let (fn,u,k) ← sample fun _ => proof.fn
  unless width == n + 1 && fn.fn_temps.length == width &&
      directCalls fn.fn_body == some (slots.map (poolId 0)) do
    throw <| IO.userError s!"Unexpected {shape} output at {n}"
  IO.println s!"{shape},{n},{width},{copies},{t},{h},{u},{k}"

def main (args : List String) : IO Unit := do
  IO.println "shape,n,calls,append_left_cells,layout_ns,layout_allocs,function_ns,function_allocs"
  let _ ← sample fun _ => 0
  let (_,t,h) ← sample fun _ => 0
  let (_,u,k) ← sample fun _ => 0
  IO.println s!"control,0,0,0,{t},{h},{u},{k}"
  for arg in args do
    let some n := arg.toNat? | throw <| IO.userError s!"Expected an argument count, got {arg}"
    let keys := List.ofFn fun i : Fin (n+1) => decide (i.val % 2 = 1)
    let client := TestImportBuilder.build false true keys
    run client.tree client.ready "nested" n (n * (n + 1) / 2) (keys.reverse.map TestImportProviders.position)
    run (wide n) (ready n) "wide" n n (List.replicate n 0 ++ [1])
