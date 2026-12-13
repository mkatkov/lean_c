import LeanC.Program
import LeanC.Native.Construction
import LeanC.Native.FloatControl
import LeanC.Native.Main

/-!
A coverage proof must produce a matching state for every input in an
inhabited source domain. Delivery retains the original entry predicate
and the guarantees for every satisfying state.
-/
namespace LeanC
open Clight Native Native.Resource
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope : List Type} {I : Type u} {ctx : ScopedDraft scope}

namespace Native.Resource.Certified
variable {extras : Rules ctx.rs} {size : I → Nat}
    {α : Type} [IsCType α] {source : CExpr (ScopedDraft scope) α}
    {correct : CExpr (ScopedDraft scope) α → statement → Prop}
    {pre : Entry I} {post : I → temp_env → mem → Post}
    {write : Option (StoreRhs scope)}

/-- Neither a weaker target postcondition nor different target estimates
can repair a failed source requirement, even on an empty input domain. -/
theorem denied (refused : ¬ ctx.admits source write) (estimates : RStore ctx.rs) :
    ¬ Nonempty (Certified {ctx with store := estimates} extras source correct size pre post write) := by
  rintro ⟨c⟩
  exact refused c.resources.admission

/-- Keep proof-only indices out of executable data. The certificate
provides the original semantics and the execution proof for these exact
structurally computed fields. -/
def fromProof
    (code : statement) (bounds : RStore [StepCost, Storage])
    (proof : ∃ c : Certified ctx extras source correct size pre post write,
      c.code = code ∧ c.bounds = bounds) :
    Certified ctx extras source correct size pre post write where
  code := code
  bounds := bounds
  resources := by obtain ⟨c,_⟩ := proof; exact c.resources
  original := by obtain ⟨c,rfl,_⟩ := proof; exact c.original
  execute := by obtain ⟨c,rfl,rfl⟩ := proof; exact c.execute

/-- Fix state witnesses computed by the library independently of the
client. Keep the same source, code, execution law and costs. -/
def atInputs {J : Type v} (c : Certified ctx extras source correct size pre post write)
    (inputs : J → I) :
    Certified ctx extras source correct (fun j => size (inputs j))
      (fun j => pre (inputs j)) (fun j => post (inputs j)) write :=
  ⟨c.resources,c.code,c.bounds,c.original,fun j => c.execute (inputs j)⟩

/-- Express a lowering's postcondition in the client's source terms.
All execution bounds, context obligations and entry states remain intact. -/
def mapPost (c : Certified ctx extras source correct size pre post write)
    (next : I → temp_env → mem → Post)
    (implies : ∀ i le m tr after final, post i le m tr after final → next i le m tr after final) :
    Certified ctx extras source correct size pre next write where
  code := c.code
  bounds := c.bounds
  resources := c.resources
  original := c.original
  execute := by
    intro i xi ge fn k e le m ready
    apply Total.weaken (c.execute i xi ge fn k e le m ready)
    rintro xs last ⟨⟨after,final,eq,h⟩,limits⟩
    exact ⟨⟨after,final,eq,implies i le m _ after final h⟩,limits⟩

structure Covered (_c : Certified ctx extras source correct size pre post write) : Prop where
  domain : Nonempty I
  initialized : ∀ i, ∃ xi ge e le m, pre i xi ge e le m

variable {c : Certified ctx extras source correct size pre post write}

/-- Recover the precise entry predicate of a derived certificate. -/
abbrev entry (_c : Certified ctx extras source correct size pre post write) : Entry I := pre

def Covered.deliver (h : c.Covered) :=
  c.deliver pre h.initialized (fun _ _ _ _ _ _ ready => ready)

theorem Covered.exact (h : c.Covered) : h.deliver.val = c.code := rfl

end Native.Resource.Certified

/-- One witness suffices for existence. The execution proof quantifies
over every environment and memory satisfying the entry predicate. -/
private def emptyGlobals : genv :=
  globalenv ⟨[],[],tempId 0,[],PTree.empty _,rfl⟩

variable {bindings : I → IntegerBindings} {result : I → Int}

theorem Clight.CheckedScalarExpr.Prepared.covered
    {d : ScalarDecl} {value : I → d.Value}
    {a : CheckedScalarExpr (ScopedDraft scope) bindings d value .x86_64}
    (h : CheckedScalarExpr.Prepared ctx a) (size : I → Nat)
    (extras : Rules ctx.rs) [SupportsPure extras ctx.store] :
    (h.assign size extras).Covered :=
  ⟨h.domain,fun i =>
    ⟨Main.noProviders,emptyGlobals,empty_env,_,Mem.empty,(bindings i).initialized scope⟩⟩

theorem Native.Control.Prepared.covered
    {sz sg} {a : CExpr (ScopedDraft scope) (CIntType sz sg)} {tree : Control a}
    (h : Control.Prepared ctx tree bindings result) (size : I → Nat)
    (extras : Rules ctx.rs) [SupportsPure extras ctx.store] :
    (h.assign size extras).Covered :=
  ⟨h.domain,fun i =>
    ⟨Main.noProviders,emptyGlobals,empty_env,_,Mem.empty,(bindings i).initialized scope⟩⟩

theorem CExpr.DefinedI32.covered {a : CExpr (ScopedDraft scope) CInt32Type}
    {inputs : I → I32Bindings (ScopedDraft scope)}
    (h : a.DefinedI32 ctx inputs result) (size : I → Nat)
    (extras : Rules ctx.rs) [SupportsPure extras ctx.store] :
    (h.assign size extras).Covered :=
  h.control.covered size extras

theorem FloatControl.Prepared.covered {fmt : BinaryFloatFormat}
    {a : CExpr (ScopedDraft scope) (CFloatType fmt.size)} {tree : FloatControl fmt a}
    {value : I → FloatModel.FloatObservation}
    (h : FloatControl.Prepared ctx tree bindings value) (size : I → Nat)
    (extras : Rules ctx.rs) [SupportsPure extras ctx.store] :
    (h.assign size extras).Covered :=
  ⟨h.domain,fun i =>
    ⟨Main.noProviders,emptyGlobals,empty_env,_,Mem.empty,(bindings i).initialized scope⟩⟩

open CompCert4Lean.Common.Events (E0)
variable {k : Model.Kind} {source : CExpr (ScopedDraft scope) (ScalarType k)}
    {lookup : I → Nat → Option Int} {value : I → Int} {body : expr}

/-- A single source tree must work for every input. Its root kind follows
from the source derivation on any member of the inhabited domain. -/
theorem Native.scalar_certifiable_iff (ctx : ScopedDraft scope)
    (source : CExpr (ScopedDraft scope) (ScalarType k)) (lookup : I → Nat → Option Int)
    (value : I → Int) :
    (∃ code, ScalarCorrect (k := k) ctx source lookup value code) ↔
      Nonempty I ∧ ctx.admits source ∧
        ∃ tree, ∀ i, ScalarEval (lookup i) k source tree (value i) := by
  constructor
  · rintro ⟨_,h⟩
    obtain ⟨tree,_,run⟩ := h.source_term
    exact ⟨h.domain,h.resources.admission,tree,run⟩
  · rintro ⟨domain,allowed,tree,run⟩
    have typed : Model.resultKind tree = k := by
      obtain ⟨i⟩ := domain
      exact (run i).correct.1
    let a : CheckedScalar (ScopedDraft scope) lookup k value := ⟨source,tree,typed,run⟩
    let cert := certifyScalar (ctx := ctx) a (.ofAdmission allowed)
    exact ⟨cert.val,cert.property⟩

/-- Deliver the existing scalar expression at a fresh temporary. The
context's target laws are required in addition to its source proof. -/
def Native.ScalarCorrect.assign (h : ScalarCorrect (k := k) ctx source lookup value body)
    (size : I → Nat) (extras : Rules ctx.rs) [SupportsPure extras ctx.store] :
    Certified ctx extras source
      (fun src stmt => ∃ code, stmt = .Sset (tempId scope.length) code ∧
        ScalarCorrect (k := k) ctx src lookup value code) size
      (fun i _ _ _ le _ => Matches (CheckedScalar.inScope scope (lookup i)) le)
      (fun i le m tr last after => tr = E0 ∧ after = m ∧
        Matches (CheckedScalar.inScope scope (lookup i)) last ∧
        last = PTree.set (tempId scope.length) (represent (value i)) le) := by
  refine ⟨h.resources,.Sset (tempId scope.length) body,pureCosts,⟨body,rfl,h⟩,?_⟩
  intro i xi ge fn cont e le m init
  obtain ⟨kept,run⟩ := (h.implements i).2 init ge e m xi fn cont (size i)
  apply Total.weaken (include_context (extras := extras) (ctx := ctx) run)
  exact fun _ _ step => ⟨⟨_,m,step.1.result,step.1.silent,rfl,kept,rfl⟩,step.2⟩

theorem Native.ScalarCorrect.covered (h : ScalarCorrect (k := k) ctx source lookup value body)
    (size : I → Nat) (extras : Rules ctx.rs) [SupportsPure extras ctx.store] :
    (h.assign size extras).Covered := by
  refine ⟨h.domain,fun i => ?_⟩
  obtain ⟨le,init⟩ := (h.implements i).1
  exact ⟨Main.noProviders,emptyGlobals,empty_env,le,Mem.empty,init⟩


/-- A scalar can be delivered on exactly the inhabited domains where one
source term implements the specified function within the context's limits.
Every supported target context receives that very expression at a fresh slot. -/
theorem Native.scalar_expr_coverage {d : ScalarDecl} (ctx : ScopedDraft scope)
    (source : CExpr (ScopedDraft scope) d.type) (env : I → IntegerBindings)
    (f : I → d.Value) :
    (∃ (a : CheckedScalarExpr (ScopedDraft scope) env d f .x86_64) (ready : a.Prepared ctx),
      a.term.expr = source ∧
      ScalarExprCorrect d source (fun i => (env i).inScope scope) f (certifyScalarExpr a ready).val ∧
      (∀ i, IntegerMatches ((env i).inScope scope) ((env i).temps scope.length)) ∧
      ∀ (size : I → Nat) (extras : Rules ctx.rs) [SupportsPure extras ctx.store],
        ∃ h : (ready.assign size extras).Covered,
          h.deliver.val = .Sset (tempId scope.length) (certifyScalarExpr a ready).val) ↔
    Nonempty I ∧ ctx.admits source ∧
      ∃ t : ScalarTerm (ScopedDraft scope) d, t.expr = source ∧
        ∀ i, t.Evaluates .x86_64 (env i) (d.observe (f i)) := by
  constructor
  · rintro ⟨a,h,rfl,_,_⟩
    exact ⟨h.domain,h.resources.admission,a.term,rfl,a.evaluates⟩
  · rintro ⟨domain,allowed,t,rfl,run⟩
    let a : CheckedScalarExpr (ScopedDraft scope) env d f .x86_64 := ⟨t,run⟩
    have ready : a.Prepared ctx := ⟨.ofAdmission allowed,domain⟩
    exact ⟨a,ready,rfl,(certifyScalarExpr a ready).property.2.2,
      fun i => (env i).initialized scope,
      fun size extras _ => ⟨ready.covered size extras,ready.assign_exact size extras⟩⟩

namespace CFunc.Body
variable {scope : List Type} {α : Type} [IsCType α] {e : CExpr (ScopedDraft scope) α}

/-- The result is the exact covered assignment for the stored computation.
Its indexed certificate fixes the input relation, postcondition and costs. -/
def Implements (b : CFunc.Body scope e) :
    (b.inputs → Nat) → (extras : Rules b.context.rs) → SupportsPure extras b.context.store →
    statement → Prop :=
  match b with
  | .integer h => fun size extras support code =>
    letI := support
    ∃ w : (h.assign size extras).Covered, w.deliver.val = code
  | .floating h => fun size extras support code =>
    letI := support
    ∃ w : (h.assign size extras).Covered, w.deliver.val = code
  | .scalar h => fun size extras support code =>
    letI := support
    ∃ w : (h.assign size extras).Covered, w.deliver.val = code

/-- Reuse each family's compiler and proof. No client-supplied target
expression, destination or proof of generated instructions is involved. -/
def deliver (b : CFunc.Body scope e) (size : b.inputs → Nat)
    (extras : Rules b.context.rs) [support : SupportsPure extras b.context.store] :
    {code : statement // b.Implements size extras support code} := by
  cases b with
  | integer h | floating h | scalar h =>
    letI := support
    let w := h.covered size extras
    exact ⟨w.deliver.val,w,rfl⟩

end CFunc.Body

/-- The expression case of the registry guarantee. Its result includes
the original costs and the covered assignment for every input. -/
def CFunc.ExpressionLowering (f : CFunc.{v}) : Prop :=
    ∃ (α : Type) (_ : IsCType α) (ts : List Type) (params : CVarScope ts)
      (prototype : CFunctionType params false α) (e : CExpr (ScopedDraft ts) α)
      (b : CFunc.Body.{v} ts e),
      f = mkFuncWithBody prototype b ∧ Nonempty b.inputs ∧ CExpr.ResourceProof b.context e ∧
      b.context.requiresCost ⟨f.declaredTime⟩ ⟨f.declaredMem⟩ ∧
      b.context.requiresResources (SourceCosts.activation (e.operationCharges none) ts.length) ∧
      (∀ n, f.bodyTime n = exprTimeFn e n ∧ f.bodyMem n = exprMemFn e n ∧
        f.declaredTime n = exprTimeFn e n + 1 ∧ f.declaredMem n = exprMemFn e n + ts.length) ∧
      ∀ (size : b.inputs → Nat) (extras : Rules b.context.rs) [sup : SupportsPure extras b.context.store],
        b.Implements size extras sup (b.deliver size extras).val

theorem CFunc.Body.lowering {α : Type} [IsCType α] {ts : List Type} {params : CVarScope ts}
    (proto : CFunctionType params false α) {e : CExpr (ScopedDraft ts) α}
    (b : CFunc.Body.{v} ts e) :
    (mkFuncWithBody proto b).ExpressionLowering :=
  ⟨α,_,ts,params,proto,e,b,rfl,b.admitted.1,b.admitted.2.1,b.admitted.2.2.1,b.admitted.2.2.2,
    fun _ => ⟨rfl,rfl,rfl,rfl⟩,fun size extras _ => (b.deliver size extras).property⟩

end LeanC
