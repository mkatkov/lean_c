import LeanC.CostSpec

/-!
Source resource composition. All costs are computed from LeanC terms.
A resource chooses its local charges and uses its existing CResource
instance for sequencing and control. Calls include their argument trees.
-/

namespace LeanC
namespace CExpr
universe u
variable {Γ : Type u} [CContext Γ] {R : Type} [CResourceType R] [CResource R]

/-- The operation determines which operands may be skipped. -/
def shortCircuit {Op : Type} [IsCBinOp Op] (op : Op) : Bool :=
  match binaryOperation op with
  | .land | .lor => true
  | _ => false

/-- Read the local charge from the existing typed node. The branch
decision belongs to branchCombine. Only the typed callee slot, signature
and declared contract enter the invocation charge. -/
def localCharge (prices : SourceCharges R) {α : Type} [IsCType α] : CExpr Γ α → R
  | @CExpr.lit _ _ a inst l _ => @prices.literal a inst l
  | @CExpr.var _ _ _ _ v => prices.variableAt (CContext.bindings Γ) v.toNat
  | @CExpr.addr _ _ _ _ _ _ v _ => prices.address (CContext.bindings Γ) v.toNat
  | @CExpr.unop _ _ _ a b _ _ _ _ op _ => prices.unary (unaryOperation op) a b
  | @CExpr.binop _ _ _ a b _ _ _ _ op _ _ => prices.binary (binaryOperation op) a a b
  | @CExpr.shift _ _ _ a c b _ _ _ _ _ _ _ op _ _ => prices.binary (binaryOperation op) a c b
  | @CExpr.cast _ _ _ _ _ _ _ op => prices.conversion op
  | @CExpr.ptrAdd _ _ a _ sz sg _ _ _ _ _ _ => prices.pointerAdd a (CIntType sz sg)
  | @CExpr.deref _ _ a _ _ _ => prices.load a
  | @CExpr.index _ _ _ a n _ _ _ _ _ i => prices.index a n (some i.val)
  | @CExpr.indexAt _ _ _ a n _ _ _ _ _ _ _ _ => prices.index a n none
  | @CExpr.field _ _ s _ _ _ _ _ i member _ _ => prices.field s i member
  | @CExpr.tern _ _ _ _ _ _ _ _ _ => CResource.zero
  | @CExpr.invoke _ _ α _ _ params callee _ dt dm =>
    CResource.seqCombine (prices.invoke (CContext.bindings Γ)
      ⟨callee.toNat,CFunctionType params false α,dt,dm⟩) prices.dispatch

/-- Charge each operation once after its operands. The branch rule
accounts for the decision. The charge for an invocation covers dispatch
and its callee. -/
def resource (charge : {β : Type} → [IsCType β] → CExpr Γ β → R)
    {α : Type} [IsCType α] (e : CExpr Γ α)
    (allowSkip : Bool → R → R := fun _ x => x) : R :=
  match e with
  | .lit _ _ | .var _ | @CExpr.addr _ _ _ _ _ _ _ _ => charge e
  | @CExpr.unop _ _ _ _ _ _ _ _ _ _ a
  | @CExpr.cast _ _ _ _ _ _ a _
  | @CExpr.deref _ _ _ _ _ a
  | @CExpr.field _ _ _ _ _ _ _ a _ _ _ _
  | @CExpr.index _ _ _ _ _ _ _ _ a _ _ => CResource.seqCombine (resource charge a allowSkip) (charge e)
  | @CExpr.binop _ _ _ _ _ _ _ _ _ op a b =>
    CResource.seqCombine (CResource.seqCombine (resource charge a allowSkip)
      (allowSkip (shortCircuit op) (resource charge b allowSkip))) (charge e)
  | @CExpr.shift _ _ _ _ _ _ _ _ _ _ _ _ _ _ a b
  | @CExpr.ptrAdd _ _ _ _ _ _ _ _ _ a b _
  | @CExpr.indexAt _ _ _ _ _ _ _ _ _ _ a _ b =>
    CResource.seqCombine (CResource.seqCombine (resource charge a allowSkip) (resource charge b allowSkip)) (charge e)
  | .tern g a b => CResource.seqCombine (resource charge g allowSkip)
      (CResource.branchCombine (resource charge a allowSkip) (resource charge b allowSkip))
  | @CExpr.invoke _ _ _ _ ts params _ args _ _ =>
    (List.ofFn fun i => @resource charge (ts.get i) (params.witnessAt i) (args i) allowSkip).foldr
      CResource.seqCombine (charge e)

def work {α : Type} [IsCType α] : CExpr Γ α → StepCost
  | .lit l _ => litTimeCost l
  | .invoke _ _ dt _ => ⟨fun n => dt n + 1⟩
  | _ => ⟨fun _ => 1⟩

def scratch {α : Type} [IsCType α] : CExpr Γ α → CellCost
  | .lit l _ => litMemCost l
  | .invoke _ _ _ dm => ⟨dm⟩
  | _ => CResource.zero

private theorem fold_work {k : Nat} (a : Fin k → StepCost) (last : StepCost) (n : Nat) :
    ((List.ofFn a).foldr CResource.seqCombine last).val n =
      (List.ofFn fun i => (a i).val n).sum + last.val n := by
  induction k with
  | zero => simp
  | succ k ih =>
    simp only [List.ofFn_succ, List.foldr_cons, List.sum_cons]
    change (a 0).val n + _ = _
    rw [ih, Nat.add_assoc]

private theorem fold_cells {k : Nat} (a : Fin k → CellCost) (last : CellCost) (n : Nat) :
    ((List.ofFn a).foldr CResource.seqCombine last).val n =
      (List.ofFn fun i => (a i).val n).foldr Nat.max (last.val n) := by
  induction k with
  | zero => simp
  | succ k ih =>
    simp only [List.ofFn_succ, List.foldr_cons]
    change Nat.max ((a 0).val n) _ = _
    rw [ih]

private theorem work_seq (a b : StepCost) (n : Nat) :
    (CResource.seqCombine a b).val n = a.val n + b.val n := rfl
private theorem work_choice (a b : StepCost) (n : Nat) :
    (CResource.branchCombine a b).val n = max (a.val n) (b.val n) + 1 := rfl
private theorem cells_seq (a b : CellCost) (n : Nat) :
    (CResource.seqCombine a b).val n = max (a.val n) (b.val n) := rfl
private theorem cells_choice (a b : CellCost) (n : Nat) :
    (CResource.branchCombine a b).val n = max (a.val n) (b.val n) := rfl
private theorem cells_zero (n : Nat) : (CResource.zero : CellCost).val n = 0 := rfl

/-- For every source expression the two mandatory costs are instances
of the same resource traversal. The statement is uniform in input size. -/
theorem standard {α : Type} [IsCType α] (e : CExpr Γ α) (n : Nat) :
    (e.resource work).val n = exprTimeFn e n ∧
    (e.resource scratch).val n = exprMemFn e n := by
  match e with
  | .lit _ _ | .var _ | @CExpr.addr _ _ _ _ _ _ _ _ => exact ⟨rfl,rfl⟩
  | @CExpr.unop _ _ _ _ _ _ _ _ _ _ a
  | @CExpr.cast _ _ _ _ _ _ a _
  | @CExpr.deref _ _ _ _ _ a
  | @CExpr.field _ _ _ _ _ _ _ a _ _ _ _
  | @CExpr.index _ _ _ _ _ _ _ _ a _ _ =>
    obtain ⟨t,m⟩ := standard a n
    simp only [resource,work,scratch,work_seq,cells_seq,cells_zero,exprTimeFn,exprMemFn,
      t,m,Nat.max_zero, and_self]
  | @CExpr.binop _ _ _ _ _ _ _ _ _ _ a b
  | @CExpr.shift _ _ _ _ _ _ _ _ _ _ _ _ _ _ a b
  | @CExpr.ptrAdd _ _ _ _ _ _ _ _ _ a b _
  | @CExpr.indexAt _ _ _ _ _ _ _ _ _ _ a _ b =>
    obtain ⟨ta,ma⟩ := standard a n
    obtain ⟨tb,mb⟩ := standard b n
    simp only [resource,work,scratch,work_seq,cells_seq,cells_zero,exprTimeFn,exprMemFn,
      ta,ma,tb,mb,Nat.max_zero, and_self]
  | .tern g a b =>
    obtain ⟨tg,mg⟩ := standard g n
    obtain ⟨ta,ma⟩ := standard a n
    obtain ⟨tb,mb⟩ := standard b n
    simp only [resource,work_seq,work_choice,cells_seq,cells_choice,exprTimeFn,exprMemFn,
      tg,mg,ta,ma,tb,mb,Nat.add_assoc, and_self]
  | @CExpr.invoke _ _ _ _ ts params _ args dt dm =>
    have ih := fun i => @standard (ts.get i) (params.witnessAt i) (args i) n
    simp only [resource,work,scratch,fold_work,fold_cells,exprTimeFn,exprMemFn,
      fun i => (ih i).1,fun i => (ih i).2,Nat.add_assoc, and_self]


/-- A context may use its own charge for an operation. Install the
derived value alongside the resources already in the caller's scope. -/
def addResource {scope : List Type} {α : Type} [IsCType α]
    (e : CExpr (ScopedDraft scope) α) (ctx : ScopedDraft scope)
    (charge : {β : Type} → [IsCType β] → CExpr (ScopedDraft scope) β → R) :=
  CContext.setResource ctx (e.resource charge)

/-- Both standard projections travel through the same typed context as
additional resources. The scope is unchanged when adding a resource. -/
def costs {scope : List Type} {α : Type} [IsCType α]
    (e : CExpr (ScopedDraft scope) α) (ctx : ScopedDraft scope) :=
  e.addResource (e.addResource ctx scratch) work

theorem costs_get {scope : List Type} {α : Type} [IsCType α]
    (e : CExpr (ScopedDraft scope) α) (ctx : ScopedDraft scope) (n : Nat) :
    ((e.costs ctx).store.get .head : StepCost).val n = exprTimeFn e n ∧
    ((e.costs ctx).store.get (.tail .head) : CellCost).val n = exprMemFn e n ∧
    ∀ {S : Type} (slot : ResMem ctx.rs S),
      (e.costs ctx).store.get (.tail (.tail slot)) = ctx.store.get slot :=
  ⟨(e.standard n).1,(e.standard n).2,fun _ => rfl⟩

end CExpr

/-- Retain the original right operand for assignment resource proofs.
The left expression supplies the address. -/
abbrev StoreRhs (scope : List Type) :=
  Σ α : Type, Σ inst : IsCType α, @CExpr (ScopedDraft scope) _ α inst

def storeRhs {α : Type} [inst : IsCType α] (rhs : CExpr (ScopedDraft scope) α) :
    Option (StoreRhs scope) := some ⟨α,inst,rhs⟩

/-- Include the location, right operand and store in the same requirement. -/
def CExpr.operationCost {scope : List Type} {α : Type} [IsCType α]
    (source : CExpr (ScopedDraft scope) α) (write : Option (StoreRhs scope))
    {R : Type} [CResourceType R] [CResource R]
    (charge : {β : Type} → [IsCType β] → CExpr (ScopedDraft scope) β → R) (store : R) : R :=
  match write with
  | none => source.resource charge
  | some ⟨β,inst,rhs⟩ =>
    letI : IsCType β := inst
    CResource.seqCombine (source.resource charge) (CResource.seqCombine (rhs.resource charge) store)

/-- Charge the same original terms under every requested source model.
An assignment includes both operands and the final store. -/
def CExpr.operationCharges {scope : List Type} {α : Type} [IsCType α]
    (source : CExpr (ScopedDraft scope) α) (write : Option (StoreRhs scope) := none) : SourceCosts :=
  fun prices => source.operationCost write (CExpr.localCharge prices) (prices.store α)

def SourceCosts.seq (first second : SourceCosts) : SourceCosts :=
  fun prices => CResource.seqCombine (first prices) (second prices)

def SourceCosts.activation (costs : SourceCosts) (parameters : Nat) : SourceCosts :=
  fun prices => CResource.seqCombine (costs prices) (prices.returning parameters)

/-- This premise can be checked from the source before constructing any code. -/
def ScopedDraft.standardAdmits {scope : List Type} {α : Type} [IsCType α] (ctx : ScopedDraft scope)
    (e : CExpr (ScopedDraft scope) α) (write : Option (StoreRhs scope) := none) : Prop :=
  ctx.requiresCost (e.operationCost write CExpr.work ⟨fun _ => 1⟩)
    (e.operationCost write CExpr.scratch CResource.zero)

theorem ScopedDraft.standardAdmits_iff {scope : List Type} {α : Type} [IsCType α]
    (ctx : ScopedDraft scope) (e : CExpr (ScopedDraft scope) α) :
    ctx.standardAdmits e ↔ ctx.requiresCost (exprTimeCost e) (exprMemCost e) := by
  have ht : e.resource CExpr.work = exprTimeCost e :=
    congrArg StepCost.mk (funext fun n => (e.standard n).1)
  have hm : e.resource CExpr.scratch = exprMemCost e :=
    congrArg CellCost.mk (funext fun n => (e.standard n).2)
  simp only [standardAdmits,CExpr.operationCost,ht,hm]

/-- Both mandatory projections and every selected source resource must
be accepted before a read or an assignment can be certified. -/
def ScopedDraft.admits {scope : List Type} {α : Type} [IsCType α] (ctx : ScopedDraft scope)
    (e : CExpr (ScopedDraft scope) α) (write : Option (StoreRhs scope) := none) : Prop :=
  ctx.standardAdmits e write ∧ ctx.requiresResources (e.operationCharges write)

theorem ScopedDraft.admits_iff {scope : List Type} {α : Type} [IsCType α]
    (ctx : ScopedDraft scope) (e : CExpr (ScopedDraft scope) α) :
    ctx.admits e ↔ ctx.requiresCost (exprTimeCost e) (exprMemCost e) ∧
      ctx.requiresResources (e.operationCharges none) :=
  and_congr_left' (ctx.standardAdmits_iff e)

theorem ScopedDraft.admits_requiring {scope : List Type} {α : Type} [IsCType α]
    {ctx : ScopedDraft scope} {e : CExpr (ScopedDraft scope) α} {req : SourceRequirement}
    (old : ctx.admits e) (proof : req (exprTimeCost e) (exprMemCost e)) :
    (ctx.requiring req).admits e :=
  (admits_iff _ _).mpr ⟨⟨((admits_iff _ _).mp old).1,proof⟩,old.2⟩

theorem ScopedDraft.constant_time {scope : List Type} {α : Type} [IsCType α]
    {ctx : ScopedDraft scope} {e : CExpr (ScopedDraft scope) α}
    (old : ctx.admits e) (calls : exprCallsO1Time e) :
    (ctx.requiring (.time TimeComplexity_O1)).admits e :=
  admits_requiring old (exprTimeSpec e calls).toCostInClass

end LeanC
