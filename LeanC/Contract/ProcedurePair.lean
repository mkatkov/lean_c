import LeanC.Contract.ProcedureArgument
import LeanC.Procedure
import LeanC.Contract.RecordClientUsage
import LeanC.Contract.Binding

/-! Calls on a live prefix. Bind each result to the typed argument
slot that it supplies to the next call. The other slots survive. -/
namespace LeanC.Procedure

inductive Route where
  | count
  | address

def Route.type : Route → Type
  | .count => CUInt64Type
  | .address => Traversal.VoidPtr

instance (r : Route) : IsCType r.type := by
  cases r <;> unfold Route.type <;> infer_instance

abbrev Proto (r : Route) := CFunctionType RecordClient.params false r.type
abbrev Ref (gs : List Type) (r : Route) := CVarRef (ScopedDraft gs) (Proto r)

structure Pair (route : Route) where
  globals : List Type
  first : Ref globals route
  second : Ref globals .count
  before : Argument globals := .forward globals
  after : Argument globals := .forward globals

def Increasing (b : Procedure) : Prop :=
  ∀ {i n : Nat}, i ≤ n → b.work.val i ≤ b.work.val n ∧ b.cells.val i ≤ b.cells.val n

namespace Pair

variable {gs : List Type} {route : Route} (ref : Ref gs route)
    (p : Pair route) (a b : Procedure)

variable (arg : Argument gs)

def args : (i : Fin RecordClient.formals.length) →
    @CExpr (ScopedDraft (gs ++ RecordClient.formals)) _ (RecordClient.formals.get i)
      (RecordClient.params.witnessAt i)
  | ⟨0,_⟩ => LocalBinding.argument gs RecordClient.params ⟨0,by decide⟩
  | ⟨1,_⟩ => arg.term.expr
  | ⟨2,_⟩ => LocalBinding.argument gs RecordClient.params ⟨2,by decide⟩

def call : CExpr (ScopedDraft (gs ++ RecordClient.formals)) route.type :=
  .invoke (params := RecordClient.params) (LocalBinding.global ref RecordClient.formals)
    (args arg) a.work.val a.cells.val

def site : CallSite := ⟨ref.toNat, Proto route, a.work.val, a.cells.val⟩

theorem single : exprCalls (call ref a arg) = [site ref a] := by
  change site ref a :: (exprCalls arg.term.expr ++ []) = _
  rw [arg.term.no_calls]
  rfl

theorem no_nested : exprNested (call ref a arg) = [] := by
  change (exprCalls arg.term.expr ++ []).map CallSite.slot = []
  rw [arg.term.no_calls]
  rfl

def charge (n : Nat) : SourceCosts :=
  SizedCall.useCost (call ref a arg) (site ref a) (single ref a arg) a.price n

def sizes (n : Nat) : Alternatives (Fin (n+1)) :=
  ⟨0,List.ofFn (@Fin.succ n),by
    intro i
    cases i using Fin.cases with
    | zero => exact .inl rfl
    | succ j => exact .inr (List.mem_ofFn.mpr ⟨j,rfl⟩)⟩

def body : Procedure where
  formals := RecordClient.formals
  params := RecordClient.params
  result := CUInt64Type
  blockWork := (call p.first a p.before).seqWork (call p.second b p.after)
  blockCells := (call p.first a p.before).seqCells (call p.second b p.after)
  calls := exprCalls (call p.first a p.before) ++ exprCalls (call p.second b p.after)
  nested := exprNested (call p.first a p.before) ++ exprNested (call p.second b p.after)
  Outcome n := Fin (n+1)
  alternatives := sizes
  charges {n} k := SourceCosts.seq (charge p.first a p.before n) (charge p.second b p.after k.val)
  usageAt {n} k := fun t m => ∃ x y,
    ((call p.first a p.before).usage n).seq ((call p.second b p.after).usage k.val) x y ∧
    t = x+1 ∧ m = y+RecordClient.formals.length

abbrev Local := ScopedDraft (p.globals ++ RecordClient.formals)

structure Admitted (ctx : Nat → p.Local) : Prop where
  first : ∀ n, CExpr.ResourceProof (ctx n) (call p.first a p.before)
  second : ∀ n, CExpr.ResourceProof (ctx n) (call p.second b p.after)
  left : ∀ n, (ctx n).coversCall (p.globals ++ RecordClient.formals) (site p.first a) (a.price n)
  right : ∀ n (k : Fin (n+1)), (ctx n).coversCall (p.globals ++ RecordClient.formals) (site p.second b) (b.price k.val)
  accepted : ∀ n, ((ctx n).forActivation RecordClient.formals.length).requiresCost
    (p.body a b).blockWork (p.body a b).blockCells
  additional : ∀ n (k : Fin (n+1)),
    ((ctx n).forActivation RecordClient.formals.length).requiresResources ((p.body a b).charges (n := n) k)
  uniform : ∀ n, (ctx n).requiresResources ((p.body a b).price n)

theorem calls : (p.body a b).calls = [site p.first a, site p.second b] := by
  simp only [body,single,List.cons_append,List.nil_append]

theorem nested : (p.body a b).nested = [] := by
  simp only [body,no_nested,List.append_nil]

theorem call_cost (n : Nat) :
    ((call ref a arg).resource CExpr.work).val n = exprTimeFn arg.term.expr 0 + a.work.val n + 3 ∧
    ((call ref a arg).resource CExpr.scratch).val n = a.cells.val n := by
  change 1+((arg.term.expr.resource CExpr.work).val n+(1+(a.work.val n+1))) = _ ∧
    max 0 (max ((arg.term.expr.resource CExpr.scratch).val n) (max 0 (a.cells.val n))) = _
  rw [(arg.term.expr.standard n).1,(arg.term.expr.standard n).2,
      (arg.term.scalarCost n).1,(arg.term.scalarCost n).2.1]
  omega

def overhead := exprTimeFn p.before.term.expr 0 + exprTimeFn p.after.term.expr 0 + 7

theorem cost (n : Nat) : (p.body a b).work.val n = a.work.val n + b.work.val n + p.overhead ∧
    (p.body a b).cells.val n = max (a.cells.val n) (b.cells.val n) + 3 := by
  change ((call p.first a p.before).resource CExpr.work).val n +
      ((call p.second b p.after).resource CExpr.work).val n + 1 = _ ∧
    max (((call p.first a p.before).resource CExpr.scratch).val n)
      (((call p.second b p.after).resource CExpr.scratch).val n) + 3 = _
  unfold overhead
  have := call_cost p.first a p.before n
  have := call_cost p.second b p.after n
  omega

theorem increasing (ha : a.Increasing) (hb : b.Increasing) : (p.body a b).Increasing := by
  intro i n le
  have := ha le
  have := hb le
  have := p.cost a b i
  have := p.cost a b n
  omega

theorem usage_fits (hb : b.Increasing) (n : Nat) :
    ((p.body a b).usage n).Fits ((p.body a b).work.val n) ((p.body a b).cells.val n) := by
  apply Procedure.usage_fits
  intro k
  change Fin (n+1) at k
  have fit := ((call p.first a p.before).resource_fits n).seq ((call p.second b p.after).resource_fits k.val)
  rw [(call_cost p.first a p.before n).1,(call_cost p.first a p.before n).2,
    (call_cost p.second b p.after k.val).1,(call_cost p.second b p.after k.val).2] at fit
  obtain ⟨x,y,h⟩ := fit.1
  refine ⟨⟨_,_,x,y,h,rfl,rfl⟩,?_⟩
  rintro _ _ ⟨x,y,run,rfl,rfl⟩
  have := fit.2 run
  have := hb (Nat.le_of_lt_succ k.isLt)
  rw [(p.cost a b n).1,(p.cost a b n).2]
  unfold overhead
  change _ ∧ y+3 ≤ _
  omega

end Pair
end LeanC.Procedure
