#!/usr/bin/env python3
"""Check the same LeanC registry theorem at several concrete wrapper depths.

    python3 scripts/benchmark_library_reuse.py 1 2 3 4 5
    python3 scripts/benchmark_library_reuse.py --reduce 5
    python3 scripts/benchmark_library_reuse.py --imports 2 10 100 1000

Each row runs in a fresh Lean process. 'reuse' applies
the imported existence theorem. 'construct' checks explicit definitions and
composes their cost equalities. 'consumer' additionally imports that exact
generated module and reuses its registry and cost proofs. The other wrapper
modes have identical imports. Optional 'reduce' checks those definitions
but normalizes the final cost from scratch, which can exceed Lean's default
heartbeat limit. A failure prints the Lean diagnostic and exits nonzero.

With --imports, check an instance of the nested byte client using abstract
provider definitions. 'compact' generates the keys by a formula. 'explicit'
spells out each key. Both verify existence, the result, call slots and bounds.
Neither unfolds the resulting expression or generates target code.

Milliseconds and raw IO.getNumHeartbeats deltas cover elaboration and checking
between markers with async elaboration off. The control measures marker overhead.
File size is the complete .olean, including definitions, metadata and proofs.
No timings include importing or building dependencies, or serializing output.
"""

import argparse
import os
import re
import subprocess
import sys
from pathlib import Path
from tempfile import TemporaryDirectory

ROOT = Path(__file__).resolve().parents[1]
HEADER = """import Lean.Elab.Command
import Tests.TestLibraryScaling
set_option Elab.async false
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.CExpr.ComputesScalar
open TestProgram TestLibraryScaling
"""
IMPORT_HEADER = """import Lean.Elab.Command
import Tests.TestImportProviders
set_option Elab.async false
open LeanC LeanC.Clight TestImportProviders
attribute [local irreducible] TestContractRegistry.Narrowing.body TestLibraryContract.alternative
  TestContractRegistry.Narrowing.registry TestLibraryContract.other provider
"""
SAMPLE = """elab "#sample" : command => do Lean.logInfo m!"sample {← IO.getNumHeartbeats} {← IO.monoNanosNow}"
"""
MARK = "#sample\n"


def wrapper(k, compose):
    prev = k - 1
    if k == 1:
        call = "invokeAt (.base (body := .signed demoReady)) demoProg (ScopedDraft.empty _) 0 .s32"
        op, value, prior = "differenceOp", 3, "initial"
        program = "demoProg"
        registry = "(demoProg.prepareExpressions (.signed demoReady)).registry"
    else:
        call = f"ok{prev}.invoke p{prev} (ScopedDraft.empty _) p{prev}.main"
        op, value, prior = "sumOp", 0, f"cost{prev}"
        program, registry = f"p{prev}", f"reg{prev}"
    code = f"""
def body{k} :=
  let call := {call} (fun _ : Unit => ())
  binary (z := fun _ => 0) (.ring .{op} rfl) call call
    (fun _ => by change ringAt .{op} .s32 {value} {value} = some 0; decide +kernel)
theorem ok{k} : body{k}.Prepared := body{k}.prepare
def p{k} := {program}.addEntry (.withComputed _ ok{k})
theorem reg{k} : p{k}.ScalarRegistry := {registry}.appendComputed body{k} ok{k}
"""
    if compose:
        code += f"""theorem cost{k} : Cost {k} (.withComputed body{k} ok{k}) :=
  step {prior} (fun _ => ⟨rfl,rfl⟩)
"""
    return code


def imported_client(mode, depth):
    cap = 3 + 4 * depth
    if mode == "explicit":
        uses = "[" + ", ".join("true" if i % 2 else "false" for i in range(depth)) + "]"
        length = "decide +kernel"
    else:
        uses = f"List.ofFn fun i : Fin {depth} => decide (i.val % 2 = 1)"
        length = "rw [List.length_ofFn]"
    return f"""theorem client :
    let p := providers false true {cap}
    let uses := {uses}
    ∃ (x : Unit → Int) (e : CExpr (ScopedDraft ((programFuncs p).map CFunc.signature)) CInt32Type)
        (tree : CExpr.ComputesInt (TestMultiImport.budget p {cap}) .s32 x e) (ready : tree.Prepared),
      (p.addEntry (.withComputed tree ready)).ScalarRegistry ∧ x () = 1 ∧
      (exprCalls e).map CallSite.slot = uses.map position ∧
      ∀ n, CFunc.returnWork e n ≤ {cap} ∧ exprMemFn e n ≤ 1 := by
  intro p uses
  have fits : 3 ≤ {cap} := by decide
  have same : 3 + 4 * uses.length = {cap} := by
    unfold uses
    {length}
  have accepted := TestMultiImport.installChain (checked false true fits)
    (bindings false true {cap}) 257 (by decide) uses (fun _ => by decide)
    (fun t m cost => accepts false true fits t m (by rw [same] at cost; exact cost))
  rw [same] at accepted
  exact accepted
"""


def client(mode, depth):
    if mode in ("compact", "explicit"):
        return imported_client(mode, depth)
    if mode == "control":
        return ""
    if mode == "consumer":
        return f"""theorem admitted : p{depth}.ScalarRegistry ∧
    TestLibraryScaling.Cost {depth} (.withComputed body{depth} ok{depth}) :=
  ⟨reg{depth},cost{depth}⟩
"""
    goal = f"theorem summary : Goal {depth} :="
    if mode == "reuse":
        return goal + f" TestLibraryReuse.reuse {depth}\n"
    compose = mode == "construct"
    code = "".join(wrapper(k, compose) for k in range(1, depth + 1))
    cost = f"cost{depth}" if compose else "fun _ => ⟨rfl,rfl⟩"
    return code + goal + f"""
  ⟨p{depth},reg{depth},rfl,rfl,rfl,rfl,rfl,.withComputed body{depth} ok{depth},rfl,{cost}⟩
"""


def run(*command, env=None):
    result = subprocess.run(command, cwd=ROOT, stdout=subprocess.PIPE,
                            stderr=subprocess.STDOUT, text=True, env=env)
    if result.returncode or "declaration uses 'sorry'" in result.stdout:
        sys.exit(result.stdout)
    return result.stdout


def measure(mode, depth, folder, header=HEADER):
    imported = mode == "consumer"
    path = Path(folder) / ("Consumer.lean" if imported else "Client.lean")
    out = path.with_suffix(".olean")
    header = "import Client\nset_option Elab.async false\n" if imported else header + SAMPLE
    path.write_text(header + MARK + client(mode, depth) + MARK, encoding="utf-8")
    env = os.environ.copy()
    env["LEAN_PATH"] = os.pathsep.join(filter(None, [folder, env.get("LEAN_PATH")]))
    try:
        output = run("lake", "env", "lean", f"--root={folder}", "-o", out, path, env=env)
    except SystemExit as error:
        sys.exit(f"{mode} at depth {depth} failed\n{error}")
    samples = re.findall(r"^sample (\d+) (\d+)$", output, re.MULTILINE)
    if len(samples) != 2:
        sys.exit(f"Missing timing markers\n{output}")
    (h0, t0), (h1, t1) = (map(int, sample) for sample in samples)
    print(f"{mode},{depth},{h1-h0},{(t1-t0)/1e6:.3f},{out.stat().st_size}", flush=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawTextHelpFormatter)
    parser.add_argument("depths", nargs="*", type=int, default=[1, 2, 3])
    variants = parser.add_mutually_exclusive_group()
    variants.add_argument("--imports", action="store_true", help="measure the typed import client")
    variants.add_argument("--reduce", action="store_true", help="also normalize the final cost from scratch")
    args = parser.parse_args()
    if any(d < 1 for d in args.depths):
        parser.error("wrapper depths must be positive")
    target = "+Tests.TestImportProviders" if args.imports else "+Tests.TestLibraryScaling"
    run("lake", "build", target)
    print(run("lake", "env", "lean", "--version").strip(), file=sys.stderr)
    print("mode,depth,raw_heartbeats,elapsed_ms,olean_bytes")
    with TemporaryDirectory() as folder:
        header = IMPORT_HEADER if args.imports else HEADER
        measure("control", 0, folder, header)
        for depth in args.depths:
            if args.imports:
                measure("compact", depth, folder, header)
                measure("explicit", depth, folder, header)
                continue
            measure("reuse", depth, folder)
            measure("construct", depth, folder)
            measure("consumer", depth, folder)
            if args.reduce:
                measure("reduce", depth, folder)


if __name__ == "__main__":
    main()
