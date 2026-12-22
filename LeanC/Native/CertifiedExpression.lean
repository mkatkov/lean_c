import LeanC.ExprUsage
import LeanC.Native.OperandResources

namespace LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (trace E0 Eapp)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Smallstep (starN)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq (Z)
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof
open LeanC.Clight LeanC.Clight.IntegerModel
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Lib.Maps

variable {Rs : List Type} {scope : List Type} {Input : Type v}

/-- The first two slots are fixed. The context can only add obligations. -/
def required (extras : Rules Rs) : Rules (StepCost :: Storage :: Rs) :=
  .cons transitions (.cons storage extras)

def withExtras (base : RStore [StepCost, Storage]) (extra : RStore Rs) :
    RStore (StepCost :: Storage :: Rs) :=
  .cons (base.get .head) (.cons (base.get (.tail .head)) extra)

/-- Keep the continuation free so that operand proofs compose. Storage
and callee preconditions can constrain the full matching environment. -/
abbrev Entry (I : Type v) := I → ExternalCalls → genv → env → temp_env → mem → Prop

/-- Low-level execution evidence for composition. `correct`, `pre` and `post`
are parameters, so this alone cannot identify the computation. A source
delivery must fix them through the prepared assignment for that source. -/
structure Certified {α : Type} [IsCType α] (ctx : ScopedDraft scope) (extras : Rules ctx.rs)
    (source : CExpr (ScopedDraft scope) α)
    (correct : CExpr (ScopedDraft scope) α → statement → Prop)
    (size : Input → Nat) (pre : Entry Input)
    (post : Input → temp_env → mem → Post)
    (write : Option (StoreRhs scope) := none) where
  resources : CExpr.ResourceProof ctx source write
  code : statement
  bounds : RStore [StepCost, Storage]
  original : correct source code
  execute : ∀ i xi ge fn k e le m, pre i xi ge e le m →
    Executes (required extras) (withExtras bounds ctx.store) (size i) xi ge fn k e le m code (post i le m)

variable {ctx : ScopedDraft scope} {extras : Rules ctx.rs} {size : Input → Nat}
    {α : Type} [IsCType α] {source : CExpr (ScopedDraft scope) α}
    {correct : CExpr (ScopedDraft scope) α → statement → Prop}
    {pre : Entry Input} {post : Input → temp_env → mem → Post}

namespace Certified

variable {write : Option (StoreRhs scope)}

/-- Apply a LeanC resource to the source and both sides of a store.
The resource supplies the charge for the assignment itself. -/
def resource (_c : Certified ctx extras source correct size pre post write)
    {R : Type} [CResourceType R] [CResource R]
    (charge : {β : Type} → [IsCType β] → CExpr (ScopedDraft scope) β → R) (store : R) : R :=
  source.operationCost write charge store

variable (c : Certified ctx extras source correct size pre post write)

def time : StepCost := c.resource CExpr.work ⟨fun _ => 1⟩
def cells : CellCost := c.resource CExpr.scratch CResource.zero

/-- The source costs agree with the existing expression and assignment
rules for every input size, independently of target steps. -/
theorem source_costs (n : Nat) :
    match write with
    | none => c.time.val n = exprTimeFn source n ∧ c.cells.val n = exprMemFn source n
    | some ⟨β,inst,rhs⟩ =>
      letI : IsCType β := inst
      c.time.val n = exprTimeFn source n + (assignTime (exprTimeCost rhs)).val n ∧
      c.cells.val n = max (exprMemFn source n) ((assignMem (exprMemCost rhs)).val n) := by
  cases write with
  | none => exact source.standard n
  | some w =>
    rcases w with ⟨β,inst,rhs⟩
    letI : IsCType β := inst
    change (source.resource CExpr.work).val n + ((rhs.resource CExpr.work).val n + 1) =
        exprTimeFn source n + (exprTimeFn rhs n + 1) ∧
      max ((source.resource CExpr.scratch).val n) (max ((rhs.resource CExpr.scratch).val n) 0) =
        max (exprMemFn source n) (max (exprMemFn rhs n) 0)
    rw [(source.standard n).1,(source.standard n).2,(rhs.standard n).1,(rhs.standard n).2]
    exact ⟨rfl,rfl⟩

/-- Separate target guarantees count transitions and newly accessible bytes. -/
def steps := c.bounds.get .head
def space := c.bounds.get (.tail .head)

/-- Even with no extra resources every execution has both bounds, and
all extra obligations hold on that very same history. -/
theorem guarantees (i : Input) (xi : ExternalCalls) (ge : genv) (fn : function) (k : cont)
    (e : env) (le : temp_env) (m : mem) (init : pre i xi ge e le m) :
    let start := state.State fn c.code k e le m
    Total xi ge start fun xs last =>
      (∃ le' m', last = .State fn .Sskip k e le' m' ∧ post i le m (events xs) le' m') ∧
      Budget start xs last (c.steps.val (size i)) (c.space.peak.val (size i)) (c.space.retained.val (size i)) ∧
      extras.Holds ctx.store (size i) start xs last := by
  apply Total.weaken (c.execute i xi ge fn k e le m init)
  intro xs last h
  obtain ⟨answer, time, memBound, extensions⟩ := h
  exact ⟨answer, ⟨time, memBound.space, memBound.exit⟩, extensions⟩

end Certified

/-- Facts established by a constructor about each execution, indexed by
input size. A resource can use any of these facts and the Clight steps. -/
abbrev Evidence := Nat → state → History → state → Prop

class HistoryLaw (facts : Evidence) {R : Type} [CResourceType R] [CResource R]
    (law : Law R) (v : R) : Prop where
  sound : ∀ {xi ge s xs last} (size : Nat),
    Actual xi ge s xs last → facts size s xs last → law.holds v size s xs last

/-- The same recursive derivation discharges every slot for any constructor. -/
class Supports (facts : Evidence) (extras : Rules Rs) (extra : RStore Rs) : Prop where
  sound : ∀ {xi ge s xs last} (size : Nat),
    Actual xi ge s xs last → facts size s xs last → extras.Holds extra size s xs last

instance (facts : Evidence) (values : RStore []) : Supports facts .nil values where
  sound _ _ _ := by cases values; trivial

def tail : RStore (R :: Rs) → RStore Rs
  | .cons _ vs => vs

instance {facts : Evidence} {R : Type} [CResourceType R] [CResource R] {law : Law R}
    {rules : Rules Rs} {values : RStore (R :: Rs)}
    [one : HistoryLaw facts law (values.get .head)] [more : Supports facts rules (tail values)] :
    Supports facts (.cons law rules) values where
  sound size run h := by
    cases values
    exact ⟨one.sound size run h, more.sound size run h⟩

theorem include_history (facts : Evidence) [support : Supports facts extras ctx.store]
    {base : RStore [StepCost, Storage]} {size : Nat} {xi ge s} {P : History → state → Prop}
    (run : standard.Guarantees base size xi ge s P)
    (establish : ∀ xs last, P xs last → facts size s xs last) :
    (required extras).Guarantees (withExtras base ctx.store) size xi ge s P := by
  apply Total.weaken (Total.record run)
  intro xs last h
  cases base with | cons time rest =>
  cases rest with | cons space tail =>
  cases tail
  exact ⟨h.2.1, h.2.2.1, h.2.2.2.1, support.sound size h.1 (establish xs last h.2.1)⟩

def pureHistory : Evidence := fun _ s xs last => ∃ n finish, Pure s n finish xs last

abbrev SupportsPure := @Supports Rs pureHistory

class PureLaw {R : Type} [CResourceType R] [CResource R] (law : Law R) (v : R) : Prop where
  sound : ∀ {xi ge s xs last n finish} (size : Nat),
    Actual xi ge s xs last → Pure s n finish xs last → law.holds v size s xs last

instance {R : Type} [CResourceType R] [CResource R] {law : Law R} {v : R} [one : PureLaw law v] :
    HistoryLaw pureHistory law v where
  sound size run h := by
    obtain ⟨_, _, pure⟩ := h
    exact one.sound size run pure

theorem include_context [SupportsPure extras ctx.store]
    {base : RStore [StepCost, Storage]} {n size : Nat} {xi ge s t}
    (run : standard.Guarantees base size xi ge s (Pure s n t)) :
    (required extras).Guarantees (withExtras base ctx.store) size xi ge s (Pure s n t) :=
  include_history pureHistory run (fun _ _ h => ⟨_, _, h⟩)

instance (v : CellCost) : PureLaw temporaryBytes v where
  sound _ _ pure := pure.budget.relax (Nat.le_of_eq pure.length.symm) (Nat.zero_le _) (Nat.le_refl _)

variable {bindings : Input → IntegerBindings} {d : ScalarDecl} {value : Input → d.Value}

/-- Use the existing scalar certificate as the source and type evidence. -/
def scalarOrigin (d : ScalarDecl) (bindings : Input → IntegerBindings) (value : Input → d.Value)
    (dst : ident) (src : CExpr (ScopedDraft scope) d.type) (code : statement) : Prop :=
  ∃ body, code = .Sset dst body ∧ ScalarExprCorrect d src bindings value body

def scalarPost (d : ScalarDecl) (value : Input → d.Value) (dst : ident)
    (i : Input) (le : temp_env) (m : mem) : Post :=
  fun tr le' m' => tr = E0 ∧ m' = m ∧
    ∃ v, ScalarResult d (d.observe (value i)) v ∧ le' = PTree.set dst v le

/-- Shared assignment for a checked scalar, before choosing additional
execution-history rules. Its origin retains the exact source and value. -/
def scalarAssignment (a : CheckedScalarExpr (ScopedDraft scope) bindings d value .x86_64)
    (resources : CExpr.ResourceProof ctx a.term.expr) (dst : ident)
    (fresh : ∀ i, Control.FreshFor dst (bindings i)) :
    {code : statement // CExpr.ResourceProof ctx a.term.expr ∧
      (∀ i, Control.FreshFor dst (bindings i)) ∧ scalarOrigin d bindings value dst a.term.expr code} :=
  ⟨.Sset dst (lowerScalarExpr a.term),resources,fresh,_,rfl,scalar_expr_lowering a⟩


def certifyScalarIn (ctx : ScopedDraft scope) (extras : Rules ctx.rs)
    [SupportsPure extras ctx.store] (size : Input → Nat)
    (a : CheckedScalarExpr (ScopedDraft scope) bindings d value .x86_64) (resources : CExpr.ResourceProof ctx a.term.expr)
    (dst : ident)
    (fresh : ∀ i, Control.FreshFor dst (bindings i)) :
    Certified ctx extras a.term.expr (scalarOrigin d bindings value dst) size
      (fun i _ _ _ le _ => IntegerMatches (bindings i) le)
      (fun i le m tr le' m' => scalarPost d value dst i le m tr le' m' ∧ IntegerMatches (bindings i) le') := by
  let assignment := scalarAssignment a resources dst fresh
  refine ⟨assignment.property.1,assignment.val,pureCosts,assignment.property.2.2,?_⟩
  intro i xi ge fn k e le m init
  obtain ⟨v, observed, all⟩ := scalar_resources (scalar_expr_lowering a) i
  apply Total.weaken (include_context (extras := extras) (ctx := ctx)
    (all init ge e m (size i) xi fn dst k))
  intro xs last h
  refine ⟨⟨_, m, h.1.result, ⟨h.1.silent, rfl, v, observed, rfl⟩, ?_⟩, h.2⟩
  intro j kind y found
  exact (PTree.gso v le (fresh i j kind y found)).trans (init j kind y found)

variable {sz : CIntSize} {sg : Bool} {a : CExpr (ScopedDraft scope) (CIntType sz sg)}

def controlOrigin (bindings : Input → IntegerBindings) (value : Input → Int) (tests : Input → Nat)
    (dst : ident) (src : CExpr (ScopedDraft scope) (CIntType sz sg)) (code : statement) : Prop :=
  ∃ p : Control src, Control.Correct p dst code ∧ ∀ i, Control.EvalIn (bindings i) p (value i) (tests i)

def certifyControlIn (ctx : ScopedDraft scope) (resources : CExpr.ResourceProof ctx a)
    (extras : Rules ctx.rs)
    [SupportsPure extras ctx.store] (size : Input → Nat)
    {answer : Input → Int} {tests : Input → Nat} (p : Control a) (dst : ident)
    (run : ∀ i, Control.EvalIn (bindings i) p (answer i) (tests i))
    (fresh : ∀ i, Control.FreshFor dst (bindings i)) :
    Certified ctx extras a (controlOrigin bindings answer tests dst) size
      (fun i _ _ _ le _ => IntegerMatches (bindings i) le)
      (fun i le m tr le' m' => tr = E0 ∧ m' = m ∧ IntegerMatches (bindings i) le' ∧
        le' = PTree.set dst (intValue (.ofCType sz sg) (answer i)) le) := by
  refine ⟨resources.transfer rfl, (p.emit (.Sset dst ·)), controlCosts p, ⟨p, (p.emit_correct dst), run⟩, ?_⟩
  intro i xi ge fn k e le m init
  have kept := ((p.emit_correct dst).executeIn (run i) (fresh i) init).2.1
  apply Total.weaken (include_context (extras := extras) (ctx := ctx)
    (control_resources (run i) (fresh i) init (size i) xi ge fn k e m))
  exact fun _ _ h => ⟨⟨_, m, h.1.result, h.1.silent, rfl, kept, rfl⟩, h.2⟩

/-- The frame already exists at entry. Taking the local's address costs
one assignment and no additional bytes. The original frame theorem is
part of the certificate, including allocation and release. -/
def certifyLocalAddressIn (ctx : ScopedDraft scope) (extras : Rules ctx.rs)
    [SupportsPure extras ctx.store] {frame : ObjectFrame (ScopedDraft scope)}
    (r : LocalObjectRef frame d) (resources : CExpr.ResourceProof ctx r.address)
    (dst : ident) :
    Certified ctx extras r.address
      (fun pointer code => ∃ place addr, code = .Sset dst addr ∧
        LocalAddressCorrect frame d r.slot r.lvalue pointer place addr)
      (fun _ : mem => 0)
      (fun initial _ ge e _ m => alloc_variables ge empty_env initial (Frame.locals frame.slots) e m)
      (fun initial le m tr le' m' => tr = E0 ∧ m' = m ∧
        le' = PTree.set dst (.Vptr (addressBlock r initial) CompCert4Lean.Lib.Integers.Ptrofs.zero) le) := by
  let result := certifyLocalAddress r
  refine ⟨resources.transfer rfl, .Sset dst result.val.2, pureCosts, ⟨_, _, rfl, result.property⟩, ?_⟩
  intro initial xi ge fn k e le m allocation
  have addr := ((result.property.live allocation).2.2.2.2 le).2
  apply Total.weaken (include_context (extras := extras) (ctx := ctx)
    (value_resources addr 0 xi fn dst k))
  exact fun _ _ h => ⟨⟨_, _, h.1.result, h.1.silent, rfl, rfl⟩, h.2⟩

end LeanC.Native.Resource
