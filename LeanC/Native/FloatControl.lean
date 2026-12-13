import LeanC.FloatControl
import LeanC.Native.ControlConstruction

namespace LeanC.FloatControl
open Clight Clight.IntegerModel Clight.FloatModel Clight.ScalarModel Native Native.Resource
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory (mem)
open CompCert4Lean.Common.Values (val)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope : List Type} {fmt : BinaryFloatFormat}
    {a : CExpr (ScopedDraft scope) (CFloatType fmt.size)}
    {tree : FloatControl fmt a} {b : IntegerBindings} {v : FloatObservation}

/-- Test the original guards. Only the selected expression reaches the
consumer, which may assign it or return it directly. -/
def emit {a : CExpr (ScopedDraft scope) (CFloatType fmt.size)}
    (p : FloatControl fmt a) (use : expr → statement) : statement :=
  match a, p with
  | _, .scalar term => use (lowerScalarExpr term)
  | _, .tern guard y n => branchCode guard (emit y use) (emit n use)

/-- Upper bound on the number of Clight transitions before the consumer. -/
def testBound {a : CExpr (ScopedDraft scope) (CFloatType fmt.size)}
    (p : FloatControl fmt a) : Nat :=
  match a, p with
  | _, .scalar _ => 0
  | _, .tern guard y n => maxTests guard + 1 + max (testBound y) (testBound n)

def bounds (p : FloatControl fmt a) : RStore [StepCost,Storage] :=
  costs ⟨fun _ => p.testBound + 1⟩ CResource.zero CResource.zero

/-- The selected code is well typed and must yield the specified value.
All tests leading to it leave the initial environment and memory intact. -/
theorem selected (run : tree.Evaluates b v) (use : expr → statement) :
    ∃ value : val, ScalarResult (.floating fmt) (.floatResult v) value ∧
    ∃ code : expr, typeof code = floatType fmt ∧
    ∃ tests, tests ≤ tree.testBound ∧
    ∀ {le : temp_env}, IntegerMatches b le →
    ∀ (ge : genv) (e : env) (m : mem) (xi : ExternalCalls) (fn : function) (k : cont),
      ExactValue ge e le m code value ∧
      Silent xi ge tests (.State fn (tree.emit use) k e le m)
        (.State fn (use code) k e le m) := by
  induction run with
  | @scalar term _ eval =>
    obtain ⟨value,obs,exactVal⟩ := (scalar_expr_exact eval).result
    refine ⟨value,obs,_,lowerScalarExpr_type term,0,Nat.le_refl _,?_⟩
    intro le init ge e m xi fn k
    exact ⟨exactVal init ge e m,.done _⟩
  | @yes _ _ _ p _ _ y n _ tests _ test nz _ ih =>
    obtain ⟨w,obs,code,ty,t,cap,rest⟩ := ih
    refine ⟨w,obs,code,ty,tests+1+t,Nat.add_le_add (Nat.succ_le_succ (maxTests_sound test))
      (Nat.le_trans cap (Nat.le_max_left _ _)),?_⟩
    intro le init ge e m xi fn k
    have start := branch_steps test init (y.emit use) (n.emit use) xi ge fn k e m
    rw [ite_eq_left nz] at start
    obtain ⟨eval,steps⟩ := rest init ge e m xi fn k
    exact ⟨eval,Control.join start steps⟩
  | @no _ _ _ p _ _ y n tests _ test _ ih =>
    obtain ⟨w,obs,code,ty,t,cap,rest⟩ := ih
    refine ⟨w,obs,code,ty,tests+1+t,Nat.add_le_add (Nat.succ_le_succ (maxTests_sound test))
      (Nat.le_trans cap (Nat.le_max_right _ _)),?_⟩
    intro le init ge e m xi fn k
    have start := branch_steps test init (y.emit use) (n.emit use) xi ge fn k e m
    rw [ite_eq_right (by simp)] at start
    obtain ⟨eval,steps⟩ := rest init ge e m xi fn k
    exact ⟨eval,Control.join start steps⟩

namespace Prepared
variable {I : Type u} {ctx : ScopedDraft scope}
    {bindings : I → IntegerBindings} {result : I → FloatObservation}

/-- A single program for the full domain, with no input-specific specialization. -/
def lower (_ : Prepared ctx tree bindings result) : statement :=
  tree.emit (.Sset (tempId scope.length) ·)

variable (h : Prepared ctx tree bindings result)

/-- This statement executes only tests and the selected well-typed assignment.
All executions have the specified result, preserve inputs and memory, and are silent. -/
theorem implements (i : I) (size : Nat) :
    let b := (bindings i).inScope scope
    IntegerMatches b ((bindings i).temps scope.length) ∧
    (tree.pathCost b size).Fits ((a.resource CExpr.work).val size)
      ((a.resource CExpr.scratch).val size) ∧
    ∃ value : val, ScalarResult (.floating fmt) (.floatResult (result i)) value ∧
    ∃ code : expr, typeof code = floatType fmt ∧
    ∃ tests, tests ≤ tree.testBound ∧
      ∀ {le : temp_env}, IntegerMatches b le →
      ∀ (ge : genv) (e : env) (m : mem) (xi : ExternalCalls) (fn : function) (k : cont),
        let dst := tempId scope.length
        let start := state.State fn h.lower k e le m
        let last := PTree.set dst value le
        ExactValue ge e le m code value ∧
        Silent xi ge tests start (.State fn (.Sset dst code) k e le m) ∧
        IntegerMatches b last ∧
        standard.Guarantees tree.bounds size xi ge start
          (Resource.Pure start (tests+1) (.State fn .Sskip k e last m)) := by
  have run := (h.defined i).inScope
  obtain ⟨value,obs,code,ty,tests,cap,all⟩ := selected run (.Sset (tempId scope.length) ·)
  refine ⟨IntegerBindings.initialized _ _,run.path_bounds size,value,obs,code,ty,tests,cap,?_⟩
  intro le init ge e m xi fn k
  obtain ⟨eval,steps⟩ := all init ge e m xi fn k
  refine ⟨eval,steps,?_,?_⟩
  · intro j kind x found
    exact (PTree.gso value le ((bindings i).fresh scope j kind x found)).trans (init j kind x found)
  · have full := Control.join steps
      (.next (eval.step_set xi fn (tempId scope.length) k) rfl (.done _))
    exact (pure_steps full).weaken fun _ _ proof =>
      ⟨proof,standard_iff.mpr (proof.budget.relax (Nat.succ_le_succ cap)
        (Nat.le_refl _) (Nat.le_refl _))⟩

def assign (h : Prepared ctx tree bindings result) (size : I → Nat)
    (extras : Rules ctx.rs) [SupportsPure extras ctx.store] :
    Certified ctx extras a
      (fun src stmt => src = a ∧ stmt = h.lower ∧ ∀ i, tree.Evaluates (bindings i) (result i))
      size (fun i _ _ _ le _ => IntegerMatches ((bindings i).inScope scope) le)
      (fun i le m tr last after =>
        scalarPost (.floating fmt) result (tempId scope.length) i le m tr last after ∧
        IntegerMatches ((bindings i).inScope scope) last) := by
  refine ⟨h.resources,h.lower,tree.bounds,⟨rfl,rfl,h.defined⟩,?_⟩
  intro i xi ge fn k e le m init
  obtain ⟨_,_,v,obs,_,_,_,_,proof⟩ := h.implements i (size i)
  obtain ⟨_,_,kept,run⟩ := proof init ge e m xi fn k
  apply Total.weaken (include_context (extras := extras) (ctx := ctx) run)
  exact fun _ _ step =>
    ⟨⟨_,m,step.1.result,⟨step.1.silent,rfl,v,obs,rfl⟩,kept⟩,step.2⟩

theorem assign_exact (size : I → Nat) (extras : Rules ctx.rs) [SupportsPure extras ctx.store] :
    (h.assign size extras).code = h.lower := rfl

end Prepared

end LeanC.FloatControl
