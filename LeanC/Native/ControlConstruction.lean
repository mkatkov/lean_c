import LeanC.ControlConstruction
import LeanC.Native.ScalarConstruction

namespace LeanC.Native.Control
open LeanC.Clight LeanC.Native.Resource IntegerModel
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Memory (mem)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {I : Type u} {scope : List Type} {ctx : ScopedDraft scope}
    {sz : CIntSize} {sg : Bool} {a : CExpr (ScopedDraft scope) (CIntType sz sg)}
    {tree : Control a} {bindings : I → IntegerBindings} {result : I → Int}

/-- A standalone control expression requires the original source contract.
The first temporary beyond the input scope is always available. -/
def certify (p : Control a) (h : Prepared ctx p bindings result) :
    { code : statement // Prepared ctx p bindings result ∧
      code = p.emit (.Sset (tempId scope.length) ·) ∧ Correct p (tempId scope.length) code } :=
  ⟨_,h,rfl,p.emit_correct _⟩

namespace Prepared

/-- Compilation uses no input value, chosen path or runtime test count. -/
def lower (h : Prepared ctx tree bindings result) := (tree.certify h).val

variable (h : Prepared ctx tree bindings result)

theorem correct : Correct tree (tempId scope.length) h.lower :=
  (tree.certify h).property.2.2

/-- The selected path is covered by the source bound. The target step
bound is independent and counts the final assignment as well. -/
theorem implements (i : I) (size : Nat) :
    let b := (bindings i).inScope scope
    IntegerMatches b ((bindings i).temps scope.length) ∧
    ∃ tests, EvalIn b tree (result i) tests ∧
      (tree.pathCost b size).Fits ((a.resource CExpr.work).val size)
        ((a.resource CExpr.scratch).val size) ∧
      observeInt (.ofCType sz sg) (intValue (.ofCType sz sg) (result i)) = some (result i) ∧
      ∀ {le : temp_env}, IntegerMatches b le →
        ∀ (xi : ExternalCalls) (ge : genv) (fn : function) (k : cont) (e : env) (m : mem),
          let dst := tempId scope.length
          let last := PTree.set dst (intValue (.ofCType sz sg) (result i)) le
          let start := state.State fn h.lower k e le m
          IntegerMatches b last ∧
          standard.Guarantees (controlCosts tree) size xi ge start
            (Resource.Pure start (tests+1) (.State fn .Sskip k e last m)) := by
  obtain ⟨tests,run⟩ := h.defined i
  have path := run.inScope
  have unused := (bindings i).fresh scope
  refine ⟨IntegerBindings.initialized _ _,tests,path,path.path_bounds size,
    observe_int path.range,?_⟩
  intro le init xi ge fn k e m
  exact ⟨(h.correct.executeIn path unused init).2.1,
    control_resources path unused init size xi ge fn k e m⟩

/-- Recover a test witness only in the execution proof. The code and the
cost functions are structural and require no choice of such a witness. -/
def assign (h : Prepared ctx tree bindings result) (size : I → Nat)
    (extras : Rules ctx.rs) [SupportsPure extras ctx.store] :
    Certified ctx extras a
      (fun src stmt => ∃ p : Control src, Correct p (tempId scope.length) stmt ∧
        ∀ i, ∃ tests, EvalIn (bindings i) p (result i) tests)
      size (fun i _ _ _ le _ => IntegerMatches ((bindings i).inScope scope) le)
      (fun i le m tr last after => tr = E0 ∧ after = m ∧
        IntegerMatches ((bindings i).inScope scope) last ∧
        last = PTree.set (tempId scope.length) (intValue (.ofCType sz sg) (result i)) le) := by
  refine ⟨h.resources,h.lower,controlCosts tree,⟨tree,h.correct,h.defined⟩,?_⟩
  intro i xi ge fn k e le m init
  obtain ⟨_,_,_,_,_,proof⟩ := h.implements i (size i)
  obtain ⟨kept,run⟩ := proof init xi ge fn k e m
  apply Total.weaken (include_context (extras := extras) (ctx := ctx) run)
  exact fun _ _ step => ⟨⟨_,_,step.1.result,step.1.silent,rfl,kept,rfl⟩,step.2⟩

theorem assign_exact (size : I → Nat) (extras : Rules ctx.rs) [SupportsPure extras ctx.store] :
    (h.assign size extras).code = h.lower := rfl

end Prepared
end LeanC.Native.Control
