import Examples.NativeAllocation

namespace Examples.NativeControl
open Examples.ClightAllocation
open LeanC LeanC.Clight LeanC.Native
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Smallstep (starN)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- n && (n / n). The division would be undefined at the one input that skips it. -/
def guarded : Control (.binop CLandOp.land count.term.toExpr
    (.binop CDivOp.div count.term.toExpr count.term.toExpr)) :=
  .land (.ofI32 count.term) (.ofI32 (.div count.term count.term))

def result (n : Input) : Int := if n.val = 0 then 0 else 1
def tests (n : Input) : Nat := if n.val = 0 then 1 else 2

theorem guarded_source (n : Input) :
    Control.Eval (bindings n) guarded (result n) (tests n) := by
  have input := count.evaluates n
  unfold guarded result tests
  by_cases zero : n.val = 0
  · rw [ite_eq_left zero, ite_eq_left zero]
    have hx : (n.val : Int) = 0 := by omega
    rw [hx] at input
    exact .andSkip (.leaf input)
  · rw [ite_eq_right zero, ite_eq_right zero]
    have nz : (n.val : Int) ≠ 0 := by omega
    have one : (n.val : Int).tdiv n.val = 1 := by
      change ((n.val / n.val : Nat) : Int) = 1
      rw [Nat.div_self (by omega : 0 < n.val)]
      rfl
    have ok : I32DivisionDefined n.val n.val := ⟨nz, by rw [one]; rfl⟩
    have div := I32EvaluatesIn.div input input ok
    rw [one] at div
    exact .andRight (.leaf input) nz (.leaf div)

theorem fresh (n : Input) : Control.Fresh (tempId 1) (bindings n) := by
  intro i z h
  change (if i = 0 then some (n.val : Int) else none) = some z at h
  split at h
  · subst i; decide
  · contradiction

/-- Two transitions at zero, three otherwise. The original temporary, memory
and continuation are preserved, and every run of that length agrees. -/
theorem guarded_exact (n : Input) {le : temp_env}
    (init : PTree.get (tempId 0) le = some (represent n.val)) (xi : ExternalCalls)
    (ge : genv) (fn : function) (k : cont) (e : env) m tr last :
    starN (step1 xi) ge (tests n + 1)
      (.State fn (guarded.certify (tempId 1)).val k e le m) tr last ↔
      tr = E0 ∧ last = .State fn .Sskip k e (PTree.set (tempId 1) (represent (result n)) le) m := by
  have cert := (guarded.certify (tempId 1)).property
  have run := cert.execute (guarded_source n) (fresh n) (inputs_match n init)
  exact (run.2.2.2 xi ge fn k e m).exact tr last

end Examples.NativeControl
