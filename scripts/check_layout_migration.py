"""Prove exact registry equality against the pre-fusion LeanC revision.

Run after lake build, in a checkout containing the baseline commit.
Only the temporary proof file includes the previous definitions.
"""
from pathlib import Path
import re
import subprocess
import tempfile


ROOT = Path(__file__).resolve().parents[1]
MODULE = "LeanC/Native/StaticConstruction.lean"
BASELINE = "af7df5cc91299f7ad82d97128eca4acd9f841f8b"


def section(text, start, stop):
    pos = text.index(start)
    return text[pos:text.index(stop, pos)]


def insert(text, marker, proof):
    if text.count(marker) != 1:
        raise ValueError(f"Expected one occurrence of {marker}")
    return text.replace(marker, proof + "\n" + marker)


def comparison(old, current):
    # Compare the two emitter definitions in the same environment. The
    # continuation helpers they both call must themselves be unchanged.
    for start, stop in [
        ("private def invokeThen ", "private def callerFunction "),
        ("private def joinValue ", "/-- Thread each operand"),
        ("private def consumeMany ", "/-- A strict binary"),
        ("private def consumeBoth ", "/--"),
    ]:
        if section(old, start, stop) != section(current, start, stop):
            raise ValueError(f"Shared helper changed at {start}")

    previous = (section(old, "def slots {globals}", "private theorem argument_lengths") +
                section(old, "private def consume {globals}", "theorem Prepared.signature "))
    previous = re.sub(r"\bslots\b", "legacySlots", previous)
    previous = re.sub(r"\bconsume\b", "legacyConsume", previous)
    previous = previous.replace("Prepared.fn ", "Prepared.legacyFn ")
    current = insert(current, "theorem Prepared.signature ", previous + """
private theorem layout_exact (proof : ComputesScalar ctx d x e) :
    proof.layout = (proof.legacySlots, proof.legacyConsume) := by
  induction proof <;> simp only [layout, shareArgs, legacySlots, *]
  all_goals rfl

theorem Prepared.migration {proof : ComputesScalar ctx d x e} (ready : proof.Prepared) :
    ready.fn = ready.legacyFn := by
  rw [Prepared.fn, layout_exact]
  rfl

#print axioms shareArgs_eq
#print axioms Prepared.migration
""")

    function = section(old, "def CFunc.ReturnsScalar.function ", "open IntegerCall in")
    function = function.replace("ReturnsScalar.function ", "ReturnsScalar.legacyFunction ")
    function = function.replace("ready.fn", "ready.legacyFn").replace(": function :=", ": Clight.function :=")
    current = insert(current, "open IntegerCall in\ntheorem CFunc.ReturnsScalar.scalar_eq", function + """
theorem CFunc.ReturnsScalar.migration {f : CFunc} (h : f.ReturnsScalar) :
    h.function = h.legacyFunction := by
  cases f with
  | withComputed _ ready => exact ready.migration
  | withSteps | measured | leaf => exact False.elim h
  | _ => rfl
""")

    marker = "theorem distinct (h : p.ScalarRegistry)"
    registry = section(old, "def definitions (h : p.ScalarRegistry)", marker)
    registry = registry.replace("definitions", "legacyDefinitions").replace("def linked ", "def legacyLinked ")
    registry = registry.replace(".function)", ".legacyFunction)")
    return insert(current, marker, registry + """
theorem migration (h : p.ScalarRegistry) : h.linked = h.legacyLinked := by
  have same : h.definitions = h.legacyDefinitions := by
    unfold definitions legacyDefinitions
    apply congrArg List.ofFn
    funext j
    rw [CFunc.ReturnsScalar.migration]
  unfold linked legacyLinked
  rw [same]

#print axioms migration
""")


if __name__ == "__main__":
    old = subprocess.check_output(["git", "show", f"{BASELINE}:{MODULE}"], cwd=ROOT, text=True)
    source = comparison(old, (ROOT / MODULE).read_text(encoding="utf-8"))
    with tempfile.TemporaryDirectory() as directory:
        path = Path(directory) / "LayoutMigration.lean"
        path.write_text(source, encoding="utf-8")
        subprocess.run(["lake", "env", "lean", path], cwd=ROOT, check=True)
