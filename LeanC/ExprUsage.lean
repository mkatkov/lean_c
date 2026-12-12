import LeanC.ExprResource

/-!
Source work and reusable cells along a single expression path.
An operation contributes one unit after its operands. Branch choices
overapproximate feasible control flow. A call may use any amount
permitted by its declared contract at the input size. These judgments
measure costs and carry no assertion that a value is defined.
-/
namespace LeanC
namespace CExpr
universe u

/-- A set of possible pairs of work and peak reusable cells. -/
abbrev Usage := Nat → Nat → Prop

namespace Usage
variable {p q : Usage} {a b c d : Nat}

def exactCost (work cells : Nat) : Usage :=
  fun t m => t = work ∧ m = cells

def unit : Usage := exactCost 1 0

def seq (p q : Usage) : Usage := fun t m =>
  ∃ ta ma tb mb, p ta ma ∧ q tb mb ∧ t = ta + tb ∧ m = max ma mb

def choice (p q : Usage) : Usage := fun t m => p t m ∨ q t m

/-- Charging both alternatives in the bound must allow either path
individually, including the work of making the decision. -/
def branch (p q : Usage) : Usage := (p.choice q).seq unit

def call (dt dm : Nat) : Usage :=
  seq (fun t m => t ≤ dt ∧ m ≤ dm) unit

/-- Require a path as well as bounds, so an empty cost relation
cannot discharge the proof. This is separate from value definedness. -/
def Fits (p : Usage) (work cells : Nat) : Prop :=
  (∃ t m, p t m) ∧ ∀ {t m}, p t m → t ≤ work ∧ m ≤ cells

theorem exact_fits (a b : Nat) : (exactCost a b).Fits a b :=
  ⟨⟨a,b,rfl,rfl⟩,fun h => ⟨Nat.le_of_eq h.1,Nat.le_of_eq h.2⟩⟩

theorem Fits.seq (l : p.Fits a b) (r : q.Fits c d) :
    (p.seq q).Fits (a+c) (max b d) := by
  obtain ⟨ta,ma,ha⟩ := l.1
  obtain ⟨tb,mb,hb⟩ := r.1
  refine ⟨⟨_,_,ta,ma,tb,mb,ha,hb,rfl,rfl⟩,?_⟩
  rintro _ _ ⟨_,_,_,_,x,y,rfl,rfl⟩
  exact ⟨Nat.add_le_add (l.2 x).1 (r.2 y).1,max_mono (l.2 x).2 (r.2 y).2⟩

theorem Fits.op (h : p.Fits a b) : (p.seq unit).Fits (a+1) b := by
  simpa only [unit,Nat.max_zero] using h.seq (exact_fits 1 0)

theorem Fits.choice (l : p.Fits a b) (r : q.Fits c d) :
    (p.choice q).Fits (max a c) (max b d) := by
  obtain ⟨t,m,h⟩ := l.1
  refine ⟨⟨t,m,.inl h⟩,?_⟩
  rintro _ _ (x|x)
  · have := l.2 x; omega
  · have := r.2 x; omega

theorem Fits.branch (l : p.Fits a b) (r : q.Fits c d) :
    (p.branch q).Fits (max a c + 1) (max b d) := (l.choice r).op

theorem Fits.binary (l : p.Fits a b) (r : q.Fits c d) (skip : Prop) :
    ((p.seq (fun t m => q t m ∨ (skip ∧ exactCost 0 0 t m))).seq unit).Fits
      (a+c+1) (max b d) := by
  apply Fits.op
  apply Fits.seq l
  obtain ⟨t,m,h⟩ := r.1
  refine ⟨⟨t,m,.inl h⟩,?_⟩
  rintro _ _ (actual | ⟨_,rfl,rfl⟩)
  · exact r.2 actual
  · exact ⟨Nat.zero_le _,Nat.zero_le _⟩

theorem call_fits (a b : Nat) : (call a b).Fits (a+1) b :=
  Fits.op ⟨⟨a,b,Nat.le_refl _,Nat.le_refl _⟩,fun h => h⟩

theorem arguments {k : Nat} (args : Fin k → Usage) (times cells : Fin k → Nat)
    (h : ∀ i, (args i).Fits (times i) (cells i)) (dt dm : Nat) :
    ((List.ofFn args).foldr seq (call dt dm)).Fits
      ((List.ofFn times).sum + dt + 1) ((List.ofFn cells).foldr Nat.max dm) := by
  induction k with
  | zero => simpa using call_fits dt dm
  | succ k ih =>
    simp only [List.ofFn_succ, List.foldr_cons, List.sum_cons, Nat.add_assoc]
    simpa only [Nat.add_assoc] using (h 0).seq (ih (fun i => args i.succ)
      (fun i => times i.succ) (fun i => cells i.succ) (fun i => h i.succ))
end Usage

variable {Γ : Type u} [CContext Γ]

/-- Use the same operator token as the source evaluator. -/
def shortCircuit {Op : Type} [IsCBinOp Op] (op : Op) : Bool :=
  match emitBinOp op with
  | "&&" | "||" => true
  | _ => false

/-- Only logical binary operations can skip the right operand.
The relation permits either choice whenever a guard is present.
Argument expressions use the actual converted trees in the prototype. -/
def usage {α : Type} [IsCType α] (n : Nat) : CExpr Γ α → Usage
  | .lit l _ => .exactCost (litTimeFn l n) (litMemFn l n)
  | .var _ | @CExpr.addr _ _ _ _ _ _ _ _ => .unit
  | @CExpr.unop _ _ _ _ _ _ _ _ _ _ a
  | @CExpr.cast _ _ _ _ _ _ a _
  | @CExpr.deref _ _ _ _ _ a
  | @CExpr.field _ _ _ _ _ _ _ a _ _ _ _
  | @CExpr.index _ _ _ _ _ _ _ _ a _ _ => (usage n a).seq .unit
  | @CExpr.binop _ _ _ _ _ _ _ _ _ op a b =>
    ((usage n a).seq (fun t m => usage n b t m ∨
      ((shortCircuit op = true) ∧ Usage.exactCost 0 0 t m))).seq .unit
  | @CExpr.shift _ _ _ _ _ _ _ _ _ _ _ _ _ _ a b
  | @CExpr.ptrAdd _ _ _ _ _ _ _ _ _ a b _
  | @CExpr.indexAt _ _ _ _ _ _ _ _ _ _ a _ b => ((usage n a).seq (usage n b)).seq .unit
  | .tern g a b => (usage n g).seq ((usage n a).branch (usage n b))
  | @CExpr.invoke _ _ _ _ ts params _ _ args dt dm =>
    (List.ofFn fun i => @usage (ts.get i) (params.witnessAt i) n (args i)).foldr
      Usage.seq (.call (dt n) (dm n))
  | .call _ _ atime am dt dm =>
    (Usage.exactCost (atime n) (am n)).seq (.call (dt n) (dm n))

/-- Both costs bound the same path. Contracts for callees and for
opaque raw argument strings remain assumptions of this source model. -/
theorem usage_fits {α : Type} [IsCType α] (e : CExpr Γ α) (n : Nat) :
    (e.usage n).Fits (exprTimeFn e n) (exprMemFn e n) := by
  match e with
  | .lit l _ => exact Usage.exact_fits _ _
  | .var _ | @CExpr.addr _ _ _ _ _ _ _ _ => exact Usage.exact_fits 1 0
  | @CExpr.unop _ _ _ _ _ _ _ _ _ _ a
  | @CExpr.cast _ _ _ _ _ _ a _
  | @CExpr.deref _ _ _ _ _ a
  | @CExpr.field _ _ _ _ _ _ _ a _ _ _ _
  | @CExpr.index _ _ _ _ _ _ _ _ a _ _ => exact (usage_fits a n).op
  | @CExpr.binop _ _ _ _ _ _ _ _ _ op a b =>
    exact (usage_fits a n).binary (usage_fits b n) (shortCircuit op = true)
  | @CExpr.shift _ _ _ _ _ _ _ _ _ _ _ _ _ _ a b
  | @CExpr.ptrAdd _ _ _ _ _ _ _ _ _ a b _
  | @CExpr.indexAt _ _ _ _ _ _ _ _ _ _ a _ b =>
    exact ((usage_fits a n).seq (usage_fits b n)).op
  | .tern g a b =>
    simp only [usage,exprTimeFn,exprMemFn,Nat.add_assoc]
    exact (usage_fits g n).seq ((usage_fits a n).branch (usage_fits b n))
  | @CExpr.invoke _ _ _ _ ts params _ _ args dt dm =>
    exact Usage.arguments (fun i => @usage Γ _ (ts.get i) (params.witnessAt i) n (args i))
      (fun i => @exprTimeFn Γ _ (ts.get i) (params.witnessAt i) (args i) n)
      (fun i => @exprMemFn Γ _ (ts.get i) (params.witnessAt i) (args i) n)
      (fun i => @usage_fits (ts.get i) (params.witnessAt i) (args i) n) (dt n) (dm n)
  | .call _ _ atime am dt dm =>
    simp only [usage,exprTimeFn,exprMemFn,Nat.add_assoc]
    exact (Usage.exact_fits (atime n) (am n)).seq (Usage.call_fits (dt n) (dm n))

variable {α : Type} [IsCType α]

theorem resource_fits (e : CExpr Γ α) (n : Nat) :
    (e.usage n).Fits ((e.resource work).val n) ((e.resource scratch).val n) := by
  rw [(e.standard n).1, (e.standard n).2]
  exact e.usage_fits n

/-- A store combines the cost of computing the location, evaluating
the right operand and performing one write. -/
def assignment {β : Type} [IsCType β] (e : CExpr Γ α) (rhs : CExpr Γ β) (n : Nat) :=
  (e.usage n).seq ((rhs.usage n).seq .unit)

theorem assignment_fits {β : Type} [IsCType β] (e : CExpr Γ α) (rhs : CExpr Γ β) (n : Nat) :
    (e.assignment rhs n).Fits
      ((e.resource work).val n + ((rhs.resource work).val n + 1))
      (max ((e.resource scratch).val n) (max ((rhs.resource scratch).val n) 0)) :=
  (e.resource_fits n).seq ((rhs.resource_fits n).seq (Usage.exact_fits 1 0))

theorem Usage.Fits.relax {p : Usage} {a b c d : Nat} (h : p.Fits a b)
    (work : a ≤ c) (cells : b ≤ d) : p.Fits c d :=
  ⟨h.1,fun run => ⟨Nat.le_trans (h.2 run).1 work,Nat.le_trans (h.2 run).2 cells⟩⟩

/-- A single pair of multipliers bounds all admitted paths including
sizes below the thresholds in the asymptotic proofs. -/
theorem Usage.complexity {paths : Nat → Usage} {time : StepCost} {cells : CellCost}
    {T M : Type} [HasQuantRep .time T] [HasQuantRep .memory M]
    (fits : ∀ n, (paths n).Fits (time.val n) (cells.val n))
    (ht : CostSpec StepCost .time T time) (hm : CostSpec CellCost .memory M cells) :
    ∃ kt km : Nat, ∀ n, (paths n).Fits
      (kt * max (HasQuantRep.rep (axis := .time) (α := T) n) 1)
      (km * max (HasQuantRep.rep (axis := .memory) (α := M) n) 1) := by
  obtain ⟨kt,t⟩ := BigO.uniform ht.toCostInClass
  obtain ⟨km,m⟩ := BigO.uniform hm.toCostInClass
  exact ⟨kt,km,fun n => (fits n).relax (t n) (m n)⟩

theorem complexity (e : CExpr Γ α) {T M : Type} [HasQuantRep .time T] [HasQuantRep .memory M]
    (ht : CostSpec StepCost .time T (exprTimeCost e))
    (hm : CostSpec CellCost .memory M (exprMemCost e)) :
    ∃ kt km : Nat, ∀ n, (e.usage n).Fits
      (kt * max (HasQuantRep.rep (axis := .time) (α := T) n) 1)
      (km * max (HasQuantRep.rep (axis := .memory) (α := M) n) 1) :=
  Usage.complexity (paths := fun n => e.usage n) (fun n => e.usage_fits n) ht hm

variable {scope : List Type} {source : CExpr (ScopedDraft scope) α}
    {write : Option (StoreRhs scope)} {ctx : ScopedDraft scope}

/-- Measure a read or a store entirely in LeanC. -/
def operationUsage (e : CExpr (ScopedDraft scope) α) (rhs : Option (StoreRhs scope))
    (n : Nat) : Usage :=
  match rhs with
  | none => e.usage n
  | some ⟨β,inst,r⟩ =>
    letI : IsCType β := inst
    e.assignment r n

/-- Evidence needed before lowering. Both standard bounds and the context's
requirement concern the very same source operation. -/
structure ResourceProof (ctx : ScopedDraft scope) (e : CExpr (ScopedDraft scope) α)
    (write : Option (StoreRhs scope) := none) : Prop where
  accepted : ctx.admits e write
  bounds : ∀ n, (e.operationUsage write n).Fits
    ((e.operationCost write work ⟨fun _ => 1⟩).val n)
    ((e.operationCost write scratch CResource.zero).val n)

/-- Build the proof before choosing a target. No code or target theorem
is an input to this constructor. -/
theorem ResourceProof.derive (ok : ctx.admits source write) :
    ResourceProof ctx source write := by
  refine ⟨ok,fun n => ?_⟩
  cases write with
  | none => exact source.resource_fits n
  | some w =>
    rcases w with ⟨β,inst,rhs⟩
    letI : IsCType β := inst
    exact source.assignment_fits rhs n

/-- Changing target estimates preserves the source proof only if the
same source requirement still holds. -/
theorem ResourceProof.transfer {next : ScopedDraft scope}
    (h : ResourceProof ctx source write) (same : next.requiresCost = ctx.requiresCost) :
    ResourceProof next source write := by
  refine ⟨?_,h.bounds⟩
  unfold ScopedDraft.admits
  rw [same]
  exact h.accepted

end CExpr
end LeanC
