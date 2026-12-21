import Examples.AllocationOperands
import Tests.TestProgram
import LeanC.Native.OperationSequence

/-! Source identity at the boundary between generic sequencing and signed arithmetic. -/
namespace TestSourceIdentity
open LeanC LeanC.Native LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight

variable {scope : List Type} {ctx : ScopedDraft scope} {I : Type u}

/-- With an unrestricted origin predicate, resource admission alone decides whether a
second expression can claim the first one's code, entry and observations. -/
theorem relabel_iff {α : Type} [IsCType α] {a : CExpr (ScopedDraft scope) α}
    {extras : Rules ctx.rs} {origin size pre post}
    {c : Certified (Input := I) ctx extras a origin size pre post}
    (h : c.Covered) (b : CExpr (ScopedDraft scope) α) :
    (∃ (other : Certified ctx extras b (fun _ _ => True) size pre post)
        (k : other.Covered), k.deliver.val = h.deliver.val ∧ other.bounds = c.bounds) ↔
      ctx.admits b := by
  constructor
  · rintro ⟨other, _⟩
    exact other.resources.admission
  · intro allowed
    exact ⟨⟨.ofAdmission allowed, c.code, c.bounds, trivial, c.execute⟩,
      ⟨h.domain, h.initialized⟩, rfl, rfl⟩

/-- Fixing the source, its inputs and result, and the destination recovers
the exact library delivery for any candidate statement. Its execution proof
then uses the library's entry and observations. -/
theorem signed_delivery_iff (a : CExpr (ScopedDraft scope) CInt32Type)
    (inputs : I → I32Bindings (ScopedDraft scope)) (result : I → Int)
    (size : I → Nat) (extras : Rules ctx.rs) [SupportsPure extras ctx.store]
    (stmt : statement) :
    (∃ code, I32Correct ctx a inputs result code ∧ stmt = .Sset (tempId scope.length) code) ↔
      ∃ h : a.DefinedI32 ctx inputs result, stmt = (h.covered size extras).deliver.val := by
  constructor
  · rintro ⟨code, cert, rfl⟩
    exact ⟨cert.defined, congrArg (statement.Sset _) (cert.same_code cert.defined.correct)⟩
  · rintro ⟨h, rfl⟩
    exact ⟨h.lower, h.correct, h.assign_exact size extras⟩

open Examples.BodyAdmission TestProgram

/-- Even a signed addition can be relabeled as the rejected division
without changing the delivered statement or its target bounds. -/
example :
    let c := demoReady.assign (fun _ => 0) .nil
    ∃ (other : Certified limits.forReturn .nil bad (fun _ _ => True)
        (fun _ : Unit => 0) c.entry c.effects) (k : other.Covered),
      k.deliver.val = c.code ∧ other.bounds = c.bounds :=
  (relabel_iff (demoReady.covered (fun _ => 0) .nil) bad).mpr
    (show CExpr.ResourceProof limits.forReturn bad from sourceResources).admission

/-- Even a constant with the right result cannot replace the actual addition
in the fixed lowering. -/
example : ¬ I32Correct limits.forReturn demoBody
    (fun _ : Unit => I32Bindings.empty) (fun _ => 3) (integerLiteral .s32 3) := by
  intro replacement
  cases replacement.same_code demoReady.correct

/-- Fixing the signed relation excludes every candidate code for the division. -/
theorem bad_has_no_code (context : DraftCtx) (inputs : I → I32Bindings DraftCtx)
    (result : I → Int) : ¬ ∃ code, I32Correct context bad inputs result code := by
  rintro ⟨_, cert⟩
  obtain ⟨i⟩ := cert.defined.domain
  have impossible : (none : Option Int) = some (result i) := (cert.defined.value i).agrees
  contradiction

/-- The same division in a skipped operand still admits the control delivery. -/
example : (ready.covered (fun _ => 0) .nil).deliver.val = ready.lower :=
  ready.assign_exact (fun _ => 0) .nil

end TestSourceIdentity
