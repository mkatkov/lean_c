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

/-- Execution at the certificate's own entry, bounds and context limits.
Public assignment rules below fix `c` to the prepared source's assignment. -/
abbrev AtBounds (c : Certified ctx extras source correct size pre post write)
    (code : statement) : Prop :=
  c.Delivered pre c.steps c.space ctx.store c.time c.cells code

/-- Low-level elimination of coverage. This preserves any supplied origin
predicate, including a vacuous one. -/
def Covered.deliver (h : c.Covered) : {code : statement // c.AtBounds code} :=
  letI := h.domain
  c.deliver pre h.initialized (fun _ _ _ _ _ _ ready => ready)

theorem Covered.exact (h : c.Covered) : h.deliver.val = c.code := rfl

/-- Every delivery, including deliveries under stronger caller limits,
gives matching states for the original contract on a nonempty domain. -/
theorem Delivered.covered {domain : Entry I} {steps : StepCost} {space : Storage}
    {limits : RStore ctx.rs} {work : StepCost} {cells : CellCost} {code : statement}
    (h : c.Delivered domain steps space limits work cells code) : c.Covered := by
  refine ⟨h.inputs,fun i => ?_⟩
  obtain ⟨xi,g,e,le,m,start⟩ := h.initialized i
  exact ⟨xi,g,e,le,m,h.matchesEntry i xi g e le m start⟩

theorem delivery_iff :
    (∃ code, c.Delivered pre c.steps c.space ctx.store c.time c.cells code) ↔ c.Covered :=
  ⟨fun ⟨_,h⟩ => h.covered, fun h => ⟨_,h.deliver.property⟩⟩

theorem no_empty_delivery (empty : ¬ Nonempty I) (domain : Entry I) (steps : StepCost) (space : Storage)
    (limits : RStore ctx.rs) (work : StepCost) (cells : CellCost) :
    ¬ ∃ code, c.Delivered domain steps space limits work cells code := by
  rintro ⟨_,h⟩
  exact empty h.inputs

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

namespace Native.Control
variable {sz sg} {src : CExpr (ScopedDraft scope) (CIntType sz sg)} {tree : Control src}

/-- A candidate statement for this source, with the author's bindings and
result. The same prepared tree fixes evaluation, entry states, observations,
the fresh destination and every bound in the execution proof. -/
def Delivery (ctx : ScopedDraft scope) (src : CExpr (ScopedDraft scope) (CIntType sz sg))
    (bindings : I → IntegerBindings) (result : I → Int)
    (size : I → Nat) (extras : Rules ctx.rs) [SupportsPure extras ctx.store]
    (code : statement) : Prop :=
  ∃ (tree : Control src) (h : Prepared ctx tree bindings result),
    (h.assign size extras).AtBounds code

/-- Keep the actual preparation in the result so that a caller reusing
the statement can invoke its execution proof without recovering a tree. -/
def Prepared.deliver (h : Prepared ctx tree bindings result)
    (size : I → Nat) (extras : Rules ctx.rs) [SupportsPure extras ctx.store] :
    {code : statement // (h.assign size extras).AtBounds code} :=
  (h.covered size extras).deliver

theorem Prepared.delivery (h : Prepared ctx tree bindings result)
    (size : I → Nat) (extras : Rules ctx.rs) [SupportsPure extras ctx.store] :
    Delivery ctx src bindings result size extras (h.deliver size extras).val :=
  ⟨tree,h,(h.deliver size extras).property⟩

/-- A fixed candidate is accepted exactly when it is the emission of a
single tree evaluating the source on the whole inhabited input domain. -/
theorem delivery_iff (size : I → Nat) (extras : Rules ctx.rs) [SupportsPure extras ctx.store]
    (code : statement) :
    Delivery ctx src bindings result size extras code ↔
      Nonempty I ∧ ctx.admits src ∧ ∃ p : Control src,
        code = p.emit (.Sset (tempId scope.length) ·) ∧
        ∀ i, ∃ n, EvalIn (bindings i) p (result i) n := by
  constructor
  · rintro ⟨p,h,proof⟩
    exact ⟨proof.inputs,proof.resources.admission,p,proof.exactCode,h.defined⟩
  · rintro ⟨domain,allowed,p,rfl,run⟩
    have h : Prepared ctx p bindings result := ⟨.ofAdmission allowed,domain,run⟩
    exact h.delivery size extras

end Native.Control

def CExpr.DefinedI32.deliver {a : CExpr (ScopedDraft scope) CInt32Type}
    {inputs : I → I32Bindings (ScopedDraft scope)}
    (h : a.DefinedI32 ctx inputs result) (size : I → Nat)
    (extras : Rules ctx.rs) [SupportsPure extras ctx.store] :
    {code : statement // (h.assign size extras).AtBounds code} :=
  h.control.deliver size extras

def FloatControl.Prepared.deliver {fmt : BinaryFloatFormat}
    {a : CExpr (ScopedDraft scope) (CFloatType fmt.size)} {tree : FloatControl fmt a}
    {value : I → FloatModel.FloatObservation}
    (h : FloatControl.Prepared ctx tree bindings value) (size : I → Nat)
    (extras : Rules ctx.rs) [SupportsPure extras ctx.store] :
    {code : statement // (h.assign size extras).AtBounds code} :=
  (h.covered size extras).deliver

def Clight.CheckedScalarExpr.Prepared.deliver
    {d : ScalarDecl} {value : I → d.Value}
    {a : CheckedScalarExpr (ScopedDraft scope) bindings d value .x86_64}
    (h : CheckedScalarExpr.Prepared ctx a) (size : I → Nat)
    (extras : Rules ctx.rs) [SupportsPure extras ctx.store] :
    {code : statement // (h.assign size extras).AtBounds code} :=
  (h.covered size extras).deliver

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
        (ready.assign size extras).AtBounds
          (.Sset (tempId scope.length) (certifyScalarExpr a ready).val)) ↔
    Nonempty I ∧ ctx.admits source ∧
      ∃ t : ScalarTerm (ScopedDraft scope) [] d, t.expr = source ∧
        ∀ i, t.Evaluates .x86_64 (env i) (d.observe (f i)) := by
  constructor
  · rintro ⟨a,h,rfl,_,_⟩
    exact ⟨h.domain,h.resources.admission,a.term,rfl,a.evaluates⟩
  · rintro ⟨domain,allowed,t,rfl,run⟩
    let a : CheckedScalarExpr (ScopedDraft scope) env d f .x86_64 := ⟨t,run⟩
    have ready : a.Prepared ctx := ⟨.ofAdmission allowed,domain⟩
    exact ⟨a,ready,rfl,(certifyScalarExpr a ready).property.2.2,
      fun i => (env i).initialized scope,
      fun size extras _ => (ready.deliver size extras).property⟩

open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Values (val)

/-- Check a particular proposed assignment against its original scalar
expression and input contract. The origin uses the author's bindings.
The library restricts them to declared slots when it realizes each input. -/
theorem Native.scalar_expr_delivery_iff {d : ScalarDecl} (ctx : ScopedDraft scope)
    (src : CExpr (ScopedDraft scope) d.type) (env : I → IntegerBindings)
    (f : I → d.Value) (stmt : statement) (size : I → Nat)
    (extras : Rules ctx.rs) [SupportsPure extras ctx.store] :
    (Nonempty I ∧ ctx.admits src ∧ scalarOrigin d env f (tempId scope.length) src stmt) ↔
      ∃ (a : CheckedScalarExpr (ScopedDraft scope) env d f .x86_64) (ready : a.Prepared ctx),
        a.term.expr = src ∧ stmt = (ready.deliver size extras).val := by
  constructor
  · rintro ⟨domain,allowed,code,rfl,correct⟩
    obtain ⟨t,rfl,rfl,run⟩ := correct.source_term
    exact ⟨⟨t,run⟩,⟨.ofAdmission allowed,domain⟩,rfl,rfl⟩
  · rintro ⟨a,ready,rfl,rfl⟩
    exact ⟨ready.domain,ready.resources.admission,ready.lower,ready.assign_exact size extras,
      ready.correct⟩

/-- A matching candidate has one typed result per input in every matching
state. The pure step preserves memory and other slots. The same history
meets all selected target resource laws. -/
theorem Native.scalar_expr_delivery_behavior {d : ScalarDecl} {src : CExpr (ScopedDraft scope) d.type}
    {env : I → IntegerBindings} {f : I → d.Value} {stmt : statement}
    (h : Nonempty I ∧ ctx.admits src ∧ scalarOrigin d env f (tempId scope.length) src stmt)
    (size : I → Nat) (extras : Rules ctx.rs) [SupportsPure extras ctx.store] :
    CExpr.ResourceProof ctx src ∧
    ∃ code, stmt = .Sset (tempId scope.length) code ∧ typeof code = scalarExprType d ∧
      ∀ i, let inputs := (env i).inScope scope
        IntegerMatches inputs ((env i).temps scope.length) ∧
        ∃ v, ScalarResult d (d.observe (f i)) v ∧
          ∀ {le}, IntegerMatches inputs le →
          ∀ (xi : ExternalCalls) (ge : genv) (fn : function) (k : cont)
            (e : CompCert4Lean.Cfrontend.Clight.env) (m : mem),
            let out := PTree.set (tempId scope.length) v le
            let start := state.State fn stmt k e le m
            ExactValue ge e le m code v ∧ IntegerMatches inputs out ∧
              (required extras).Guarantees (withExtras pureCosts ctx.store) (size i) xi ge start
                (Resource.Pure start 1 (.State fn .Sskip k e out m)) := by
  obtain ⟨a,ready,rfl,rfl⟩ := (scalar_expr_delivery_iff ctx src env f stmt size extras).mp h
  refine ⟨ready.resources,ready.lower,rfl,ready.correct.type_correct,fun i => ?_⟩
  obtain ⟨_,init,v,obs,run⟩ := ready.implements i
  refine ⟨init,v,obs,?_⟩
  intro le matched xi ge fn k e m
  obtain ⟨eval,kept,step⟩ := run matched ge e m xi fn k (size i)
  exact ⟨eval,kept,include_context (ctx := ctx) (extras := extras) step⟩

/-- A single delivered statement for an integer control expression. The
source witness fixes the result, test count and path charge for each input.
The resulting assignment is exact in every matching Clight state. -/
theorem Native.control_coverage {sz sg} (ctx : ScopedDraft scope)
    (src : CExpr (ScopedDraft scope) (CIntType sz sg)) (env : I → IntegerBindings)
    (f : I → Int) :
    (∃ (p : Control src) (h : Control.Prepared ctx p env f) (code : statement),
      (∀ (size : I → Nat) (extras : Rules ctx.rs) [SupportsPure extras ctx.store],
        (h.assign size extras).AtBounds code) ∧
      ∀ i, ∃ n work,
        (∀ y m, Control.EvalIn (env i) p y m ↔ y = f i ∧ m = n) ∧
        (∀ size, p.pathCost (env i) size = CExpr.Usage.exactCost work 0 ∧
          work ≤ exprTimeFn src size) ∧
        ∀ {le}, IntegerMatches ((env i).inScope scope) le →
          Control.Result ((env i).inScope scope) (.ofCType sz sg) (f i) n
            (tempId scope.length) code le ∧
          ∀ (xi : ExternalCalls) (ge : genv) (fn : function) (k : cont)
            (e : CompCert4Lean.Cfrontend.Clight.env) (m : mem),
            ∃ selected, typeof selected = intType (.ofCType sz sg) ∧
              ExactValue ge e le m selected (intValue (.ofCType sz sg) (f i)) ∧
              Silent xi ge n (.State fn code k e le m)
                (.State fn (.Sset (tempId scope.length) selected) k e le m)) ↔
    Nonempty I ∧ ctx.admits src ∧
      ∃ p : Control src, ∀ i, ∃ n, Control.EvalIn (env i) p (f i) n := by
  constructor
  · rintro ⟨p,h,_⟩
    exact ⟨h.domain,h.resources.admission,p,h.defined⟩
  · rintro ⟨dom,ok,p,run⟩
    have h : Control.Prepared ctx p env f := ⟨.ofAdmission ok,dom,run⟩
    refine ⟨p,h,h.lower,fun size extras _ => (h.deliver size extras).property,?_⟩
    intro i
    obtain ⟨n,r⟩ := run i
    obtain ⟨work,path⟩ := r.exactPath
    refine ⟨n,work,?_,?_,?_⟩
    · intro y m
      exact ⟨fun other => other.unique r,by rintro ⟨rfl,rfl⟩; exact r⟩
    · intro size
      have here : p.pathCost (env i) size work 0 := by rw [path]; exact ⟨rfl,rfl⟩
      exact ⟨path size,((src.usage_fits size).2 (p.pathCost_subset _ _ here)).1⟩
    · intro le init
      exact ⟨h.correct.executeIn r.inScope ((env i).fresh scope) init,
        Control.selected r.inScope init (.Sset (tempId scope.length) ·)⟩

/-- Floating leaves can have different types before the selected casts.
The delivered statement reaches a typed assignment, with a value matching
the requested observation, silent execution and unchanged memory. -/
theorem Native.float_control_coverage {fmt : BinaryFloatFormat} (ctx : ScopedDraft scope)
    (src : CExpr (ScopedDraft scope) (CFloatType fmt.size)) (env : I → IntegerBindings)
    (f : I → FloatModel.FloatObservation) :
    (∃ (p : FloatControl fmt src) (h : FloatControl.Prepared ctx p env f) (code : statement),
      (∀ (size : I → Nat) (extras : Rules ctx.rs) [SupportsPure extras ctx.store],
        (h.assign size extras).AtBounds code) ∧
      ∀ i, ∃ work,
        (∀ y, p.Evaluates (env i) y ↔ y = f i) ∧
        (∀ size, p.pathCost (env i) size = CExpr.Usage.exactCost work 0 ∧
          work ≤ exprTimeFn src size) ∧
        ∃ v : val, ScalarResult (.floating fmt) (.floatResult (f i)) v ∧
        ∃ selected : expr, typeof selected = floatType fmt ∧
        ∃ n, n ≤ p.testBound ∧ ∀ {le}, IntegerMatches ((env i).inScope scope) le →
          ∀ (ge : genv) (e : CompCert4Lean.Cfrontend.Clight.env) (m : mem) (xi : ExternalCalls) (fn : function) (k : cont),
            ExactValue ge e le m selected v ∧
            Silent xi ge (n+1) (.State fn code k e le m)
              (.State fn .Sskip k e (PTree.set (tempId scope.length) v le) m)) ↔
    Nonempty I ∧ ctx.admits src ∧
      ∃ p : FloatControl fmt src, ∀ i, p.Evaluates (env i) (f i) := by
  constructor
  · rintro ⟨p,h,_⟩
    exact ⟨h.domain,h.resources.admission,p,h.defined⟩
  · rintro ⟨dom,ok,p,run⟩
    have h : FloatControl.Prepared ctx p env f := ⟨.ofAdmission ok,dom,run⟩
    refine ⟨p,h,h.lower,fun size extras _ => (h.deliver size extras).property,?_⟩
    intro i
    obtain ⟨work,path⟩ := (run i).exactPath
    obtain ⟨_,_,v,obs,selected,ty,n,cap,all⟩ := h.implements i 0
    refine ⟨work,?_,?_,v,obs,selected,ty,n,cap,?_⟩
    · exact fun y => ⟨fun other => other.unique (run i),by rintro rfl; exact run i⟩
    · intro size
      have here : p.pathCost (env i) size work 0 := by rw [path]; exact ⟨rfl,rfl⟩
      exact ⟨path size,((src.usage_fits size).2 (p.pathCost_subset _ _ here)).1⟩
    · intro le init ge e m xi fn k
      obtain ⟨eval,steps,_⟩ := all init ge e m xi fn k
      exact ⟨eval,Control.join steps (.next (eval.step_set xi fn _ k) rfl (.done _))⟩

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
    (h.assign size extras).AtBounds code
  | .floating h => fun size extras support code =>
    letI := support
    (h.assign size extras).AtBounds code
  | .scalar h => fun size extras support code =>
    letI := support
    (h.assign size extras).AtBounds code

/-- Reuse each family's compiler and proof. No client-supplied target
expression, destination or proof of generated instructions is involved. -/
def deliver (b : CFunc.Body scope e) (size : b.inputs → Nat)
    (extras : Rules b.context.rs) [support : SupportsPure extras b.context.store] :
    {code : statement // b.Implements size extras support code} := by
  cases b with
  | integer h | floating h | scalar h =>
    letI := support
    exact h.deliver size extras

/-- A stored expression selects a typed value for its consumer. Changing
the consumer preserves the original expression and its choice of arm. -/
def consume (b : CFunc.Body scope e) (use : expr → statement) : statement :=
  match b with
  | .integer (tree := tree) _ => tree.emit use
  | .floating (tree := tree) _ => tree.emit use
  | .scalar (a := a) _ => use (lowerScalarExpr a.term)

/-- Standalone delivery consumes the result in the first fresh temporary. -/
def assignment (b : CFunc.Body scope e) := b.consume (.Sset (tempId scope.length) ·)

theorem Implements.exact {b : CFunc.Body scope e} {size : b.inputs → Nat}
    {extras : Rules b.context.rs} {support : SupportsPure extras b.context.store}
    {code : statement} (impl : b.Implements size extras support code) :
    code = b.assignment := by
  cases b <;> exact impl.exactCode

theorem deliver_exact (b : CFunc.Body scope e) (size : b.inputs → Nat)
    (extras : Rules b.context.rs) [SupportsPure extras b.context.store] :
    (b.deliver size extras).val = b.assignment :=
  (b.deliver size extras).property.exact

def tests (b : CFunc.Body scope e) : Nat :=
  match b with
  | .integer (tree := p) _ => maxTests p
  | .floating (tree := p) _ => p.testBound
  | .scalar _ => 0

/-- Any evaluation of the stored source term supplies the typed value
to any consumer. Only selected tests precede it, preserving the entire
environment and memory. No postcondition on the consumer is assumed. -/
theorem Evaluates.selected {b : CFunc.Body scope e} {env : IntegerBindings} {x : b.decl.Value}
    (run : b.Evaluates env x) (use : expr → statement) :
    ∃ n, n ≤ b.tests ∧ ∃ v : val, ScalarResult b.decl (b.decl.observe x) v ∧
      ∀ {le}, IntegerMatches (env.inScope scope) le →
        ∀ xi ge fn k locals m, ∃ a, typeof a = scalarExprType b.decl ∧
          ExactValue ge locals le m a v ∧
          Silent xi ge n (.State fn (b.consume use) k locals le m)
            (.State fn (use a) k locals le m) := by
  cases b with
  | @integer _ _ sz sg =>
    obtain ⟨n,test⟩ := run
    refine ⟨n,maxTests_sound test,intValue (.ofCType sz sg) x,
      ⟨test.range,rfl,observe_int test.range⟩,?_⟩
    intro le matched
    exact Control.selected test.inScope matched use
  | floating =>
    obtain ⟨v,obs,code,ty,n,bound,all⟩ :=
      FloatControl.selected (FloatControl.Evaluates.inScope run) use
    refine ⟨n,bound,v,obs,?_⟩
    intro le matched xi ge fn k locals m
    exact ⟨code,ty,all matched ge locals m xi fn k⟩
  | @scalar _ _ _ _ _ a _ =>
    obtain ⟨v,obs,all⟩ := (scalar_expr_exact (ScalarTerm.Evaluates.inScope run)).result
    refine ⟨0,Nat.le_refl _,v,obs,?_⟩
    intro le matched xi ge fn k locals m
    exact ⟨_,lowerScalarExpr_type a.term,all matched ge locals m,.done _⟩

/-- The covered assignment follows by taking one step after selection. -/
theorem execution (b : CFunc.Body scope e) (i : b.inputs) :
    ∃ n, n ≤ b.tests ∧ ∃ v : val, ScalarResult b.decl (b.decl.observe (b.value i)) v ∧
      ∀ {le}, IntegerMatches ((b.bindings i).inScope scope) le →
        ∀ xi ge fn k env m,
          Silent xi ge (n+1) (.State fn b.assignment k env le m)
            (.State fn .Sskip k env (PTree.set (tempId scope.length) v le) m) := by
  obtain ⟨n,bound,v,obs,all⟩ := (b.computes i).selected (.Sset (tempId scope.length) ·)
  refine ⟨n,bound,v,obs,?_⟩
  intro le matched xi ge fn k env m
  obtain ⟨_,_,eval,path⟩ := all matched xi ge fn k env m
  exact Control.join path (.next (eval.step_set xi fn _ k) rfl (.done _))

/-- Extract the behavior of the actual delivered statement, including
an initialized state for every input. Source work and cells come from
the selected evaluation before any Clight execution is considered. -/
theorem Implements.behavior {b : CFunc.Body scope e} {size : b.inputs → Nat}
    {extras : Rules b.context.rs} {support : SupportsPure extras b.context.store}
    {code : statement} (impl : b.Implements size extras support code)
    {params : CVarScope scope} (prototype : CFunctionType params false α) (i : b.inputs) :
    let f := mkFuncWithBody prototype b
    let inputs := (b.bindings i).inScope scope
    (∀ x, b.Evaluates (b.bindings i) x ↔ x = b.value i) ∧
    (∃ w, ∀ n, b.pathCost (b.bindings i) n = CExpr.Usage.exactCost w 0 ∧
      f.usage n (w+1) scope.length ∧ w+1 ≤ f.declaredTime n ∧ f.declaredMem n = scope.length) ∧
    IntegerMatches inputs ((b.bindings i).temps scope.length) ∧
    ∀ {le}, IntegerMatches inputs le → ∀ xi ge fn k locals m,
      let start := state.State fn code k locals le m
      Total xi ge start fun xs last =>
        (∃ v, ScalarResult b.decl (b.decl.observe (b.value i)) v ∧
          last = .State fn .Sskip k locals (PTree.set (tempId scope.length) v le) m) ∧
        events xs = CompCert4Lean.Common.Events.E0 ∧
        (∀ edge ∈ xs, memoryOf edge.2 = m) ∧ Budget start xs last (b.tests+1) 0 0 ∧
        extras.Holds b.context.store (size i) start xs last := by
  have same := impl.exact
  subst code
  obtain ⟨unique,path⟩ := b.activation prototype i
  refine ⟨unique,path,IntegerBindings.initialized _ _,?_⟩
  intro le init xi ge fn k locals m start
  obtain ⟨n,cap,v,obs,steps⟩ := b.execution i
  apply Total.weaken (Total.record (pure_steps (steps init xi ge fn k locals m)))
  exact fun _ _ proof =>
    ⟨⟨_,obs,proof.2.result⟩,proof.2.silent,proof.2.unchanged,
      proof.2.budget.relax (Nat.succ_le_succ cap) (Nat.le_refl _) (Nat.le_refl _),
      support.sound _ proof.1 ⟨_,_,proof.2⟩⟩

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

/-- A program asking to keep the original signed value across a byte cast
must establish its range on the entire input domain. A wrapping cast
has a different specification and needs no such premise. -/
theorem Native.lossless_narrow_iff {bindings : I → Nat → Option Int} {result : I → Int}
    (ctx : ScopedDraft scope) (a : CheckedScalar (ScopedDraft scope) bindings .signedInt result) :
    (∃ code, ScalarCorrect (k := .unsignedByte) ctx a.narrow.expr bindings result code) ↔
      Nonempty I ∧ ctx.admits a.narrow.expr ∧ ∀ i, 0 ≤ result i ∧ result i ≤ 255 := by
  rw [scalar_certifiable_iff (k := .unsignedByte)]
  constructor
  · rintro ⟨domain, allowed, tree, runs⟩
    exact ⟨domain, allowed, fun i => (runs i).byte_range⟩
  · rintro ⟨domain, allowed, range⟩
    refine ⟨domain, allowed, a.narrow.tree, fun i => ?_⟩
    have run := a.narrow.evaluates i
    change ScalarEval _ _ _ _ (result i % 256) at run
    rw [Int.emod_eq_of_lt (range i).1 (Int.lt_of_le_of_lt (range i).2 (by decide))] at run
    exact run

end LeanC
