import LeanC.CallUsage
import LeanC.StaticConstruction
import Tests.TestLibcPrice

/-!
Can a different provider in the existing registry implement the two
public calls? Test the mandatory source costs before asking for any
pointer semantics, extra resource, or lowering proof.
-/
namespace Tests.LibcBody
open LeanC LeanC.Clight

def Stored (f : CFunc.{u}) (op : Traversal) : Prop :=
  ∃ ctx, ∃ ready : op.Ready ctx, f = .withTraversal op ready

/-- Forwarded arguments are variables. The scalar provider and the
continuation both have input-independent costs. -/
private theorem binding_fixed (b : CFunc.BoundCall.{u}) (n : Nat) :
    b.body.work.val n = b.body.work.val 0 ∧ b.body.cells.val n = b.body.cells.val 0 := by
  have work : b.site.declaredTime n = b.site.declaredTime 0 :=
    congrArg Nat.succ (b.provider.term.scalarCost n).1
  have cells : b.site.declaredMem n = b.site.declaredMem 0 :=
    congrArg (· + _) ((b.provider.term.scalarCost n).2.1.trans (b.provider.term.scalarCost 0).2.1.symm)
  have call : exprTimeFn b.invoke n = exprTimeFn b.invoke 0 ∧
      exprMemFn b.invoke n = exprMemFn b.invoke 0 := by
    simp only [CFunc.BoundCall.invoke, LocalBinding.argument, exprTimeFn, exprMemFn, work, cells,
      and_self]
  have cont := b.continuation.term.scalarCost
  let time (i : Nat) := (b.invoke.resource CExpr.work).val i +
    (b.continuation.term.expr.resource CExpr.work).val i + 1
  let space (i : Nat) := max ((b.invoke.resource CExpr.scratch).val i)
    ((b.continuation.term.expr.resource CExpr.scratch).val i) + 1 + b.formals.length
  change time n = time 0 ∧ space n = space 0
  unfold time space
  rw [(b.invoke.standard n).1, (b.invoke.standard 0).1, (b.invoke.standard n).2,
    (b.invoke.standard 0).2, (b.continuation.term.expr.standard n).1,
    (b.continuation.term.expr.standard 0).1, (b.continuation.term.expr.standard n).2,
    (b.continuation.term.expr.standard 0).2, call.1, call.2, (cont n).1, (cont n).2.1, (cont 0).2.1]
  exact ⟨rfl,rfl⟩

/-- Matching a traversal requires equality of the empty-input price.
A fill or copy costs three on empty input and grows with the extent,
so an upper bound of four no longer implies a constant price. -/
theorem fixed {f : CFunc.{u}} (ok : f.Executable) (old : ¬ ∃ op, Stored f op)
    (exactPrice : f.declaredTime 0 = 4) (n : Nat) :
    f.declaredTime n = f.declaredTime 0 ∧ f.declaredMem n = f.declaredMem 0 := by
  have empty := Nat.le_of_eq exactPrice
  cases ok with
  | @procedure _ proof =>
    cases proof with
    | transfer op _ =>
      change op.work.val 0 = 4 at exactPrice
      cases op <;> contradiction
    | threaded d =>
      cases d with
      | record =>
        have bad : 60 = 4 := (RecordClient.cost 0).1.symm.trans exactPrice
        contradiction
      | @compose a b _ _ _ p _ _ =>
        have bad := (p.cost a b 0).1.symm.trans exactPrice
        unfold Procedure.Pair.overhead at bad
        omega
  | @binding _ _ _ _ body proof =>
    cases proof with
    | scalar b _ => exact binding_fixed b n
    | @continued b c _ _ =>
      change (b.invoke.resource CExpr.work).val 0 + _ + 1 ≤ 4 at empty
      have head : (b.invoke.resource CExpr.work).val 0 = 8 := rfl
      omega
    | pointer b _ =>
      cases b with
      | mk _ _ _ _ use _ =>
        cases use
        · exact False.elim ((by decide : ¬ 11 ≤ 4) empty)
        · exact False.elim ((by decide : ¬ 16 ≤ 4) empty)
  | @defined _ _ _ _ _ _ b =>
    exact ⟨(b.constant n).1,(b.constant n).2.trans (b.constant 0).2.symm⟩
  | @parameters _ _ _ _ _ _ b _ =>
    exact ⟨congrArg Nat.succ (b.term.scalarCost n).1,
      congrArg (· + _) ((b.term.scalarCost n).2.1.trans (b.term.scalarCost 0).2.1.symm)⟩
  | @caller _ _ _ b k _ _ _ path =>
    exact ⟨(path.costs n).1.trans
        ((congrArg (· + 2*(k+1)) (b.constant n).1).trans (path.costs 0).1.symm),
      (path.costs n).2.trans (((b.constant n).2.trans (b.constant 0).2.symm).trans
        (path.costs 0).2.symm)⟩
  | @computed _ _ _ _ _ _ proof _ =>
    exact ⟨congrArg Nat.succ (proof.fixed n).1,(proof.fixed n).2⟩
  | @steps _ _ _ body _ _ =>
    have costs := Native.Static.Copy.body_costs body
    exact ⟨(costs n).1.trans (costs 0).1.symm,(costs n).2.trans (costs 0).2.symm⟩

  | @writer d r =>
    change (Native.Heap.WriteThrough.location d |>.resource CExpr.work).val 0 +
      ((r.expr.resource CExpr.work).val 0 + 1) + ((Native.Heap.WriteThrough.location d).resource CExpr.work).val 0 + 1 ≤ 4 at empty
    have base : ((Native.Heap.WriteThrough.location d).resource CExpr.work).val 0 = 2 := rfl
    omega
  | @traversal op ctx ready => exact False.elim (old ⟨op,ctx,ready,rfl⟩)

open Tests.LibcRegister LeanC.BoundedScan

private theorem grows (op : Traversal) : op.work.val 1 ≠ op.work.val 0 := by
  cases op <;> decide +kernel

private theorem distinguish (op other : Traversal)
    (eq : op.work.val 1 = other.work.val 1) : op = other := by
  cases op <;> cases other <;> first | rfl | contradiction

/-- Among the current executable families even the work bound alone
determines which traversal was stored. Check ordinary program lookup,
including substitution by an arbitrary checked provider. -/
theorem resolved_traversal {p : CProgram.{u}} (valid : ProgramMeetsSpec p)
    (op : Traversal) {slot : Nat} {sig : Type} {m : Nat → Nat}
    (resolved : callResolves p slot sig op.work.val m) :
    ∃ f, programFindFunc p slot = some f ∧ Stored f op := by
  obtain ⟨f,found,_,work,_⟩ := resolved
  refine ⟨f,found,?_⟩
  by_cases h : ∃ other, Stored f other
  · obtain ⟨other,ctx,ready,rfl⟩ := h
    have eq := distinguish other op (congrFun work 1)
    subst other
    exact ⟨_,ready,rfl⟩
  · have empty : f.declaredTime 0 = 4 := by rw [work]; cases op <;> decide +kernel
    have eq := (fixed (valid.definition found) h empty 1).1
    rw [work] at eq
    exact False.elim (grows op eq)

/-- The lookup and resource part of substitution. A replacement at the
same site must still satisfy all older obligations. For a new model, a
body covered by the quoted activation fits the installed call price.
No conclusion about the result of the call follows from this rule. -/
theorem substitute_price {scope : List Type} {ctx : ScopedDraft scope}
    {R : Type} [CResourceType R] [CResource R] {prices : SourceCharges R}
    {law : SourceLaw R} {limit : R} {cost body : SourceCosts}
    {p : CProgram.{u}} {site : CallSite} {g : CFunc.{u}}
    (found : programFindFunc p site.slot = some g)
    (same : funcMatchesCall g site.signature site.declaredTime site.declaredMem)
    (stored : g.sourceCharges = some (α := Nat → SourceCosts) (fun _ => body))
    (prior : g.Accounted ctx site.slot)
    (covered : (ctx.limiting prices law limit).coversCall scope site cost)
    (fits : law.covers (body prices) (cost prices)) :
    callResolves p site.slot site.signature site.declaredTime site.declaredMem ∧
    g.Accounted (ctx.limiting prices law limit) site.slot := by
  refine ⟨⟨g,found,same⟩,(g.accounted_iff ctx site.slot prices law limit stored).mpr ⟨prior,?_⟩⟩
  rw [same.1,same.2.1,same.2.2]
  exact law.trans fits covered.2

/-- Storing just the comparison probe would incorrectly require its
work even on empty inputs. The probe alone costs nine, the complete
zero-length call permits four before dispatch and argument evaluation. -/
theorem probe_rejected :
    ¬ (∀ n, exprTimeBound LibcLimits.difference n ≤ compareWork n) := by
  intro enough
  have h := enough 0
  change 9 ≤ 4 at h
  contradiction

open LeanC.Clight.IntegerModel LeanC.SizedCall
open Examples.CopyIndex (countLaw)

/-- Even in the correct parameter scope a measured term can satisfy
all the caller's prices and compute the wrong function. -/
def zero : IntegerTerm (ScopedDraft compareFormals) (.fixed .s32) := .literal .s32 0 (by decide)

def candidate : CFunc.{1} :=
  .measured (params := compareParams) (α := CInt32Type) .mk zero.expr compareWork compareCells
    ⟨fun _ => Nat.zero_le _,fun _ => Nat.zero_le _⟩

/-- A measured expression takes its context universe. ScopedDraft lives in
Type 1. Reuse the two public signatures and the original caller scope. -/
def alternative : CProgram.{1} :=
  { mods := [⟨[candidate],[]⟩,⟨[.leaf (params := Tests.LibcLink.Memchr.params)
      (α := Tests.LibcLink.Memchr.VoidPtr) .mk LibcRegistry.work LibcRegistry.cells],[]⟩],
    main := 0, pool := [] }

/-- The caller retains the existing slots, arguments, count witness,
standard bounds, and the additional load and dispatch limit. The
candidate's own stored charge is covered as well. -/
theorem price_passes (n : Nat) (fits : InRange .u64 n) :
    (programFuncs alternative).map CFunc.signature ++ compareFormals = compareScope ∧
    CountAt compareParams compareArg ⟨2,by decide⟩ LibcPrice.compareLength
      (fun j => if j = 4 then some (.u64,n) else none) n ∧
    CExpr.ResourceProof (compareBudget n) compareCall ∧
    callResolves alternative compareSite.slot compareSite.signature compareWork compareCells ∧
    candidate.Accounted (compareBudget n) compareSite.slot := by
  obtain ⟨count,paid,covered⟩ := (LibcPrice.compare_iff n n (n*2+1) fits).mpr ⟨rfl,Nat.le_refl _⟩
  refine ⟨rfl,count,paid,substitute_price (p := alternative) (g := candidate)
    (body := SourceCosts.activation (zero.expr.operationCharges none) 3)
    rfl ⟨rfl,rfl,rfl⟩ rfl (fun _ => trivial) covered ?_⟩
  exact Nat.zero_le _

/-- The stored return term evaluates to zero on every binding. For two
different single bytes this contradicts the verified reference result.
The existing executable check correctly excludes this measured term. -/
theorem wrong_result (env : IntegerBindings) :
    zero.Evaluates env 0 ∧
    ¬ zero.Evaluates env (LibcScan.memcmp (n := 1) (fun _ => 7) (fun _ => 3)) ∧
    ¬ candidate.Executable := by
  refine ⟨.literal ..,?_,fun h => by cases h⟩
  intro h
  have answer : LibcScan.memcmp (n := 1) (fun _ => 7) (fun _ => 3) = 4 := by decide +kernel
  rw [answer] at h
  have : (0 : Int) = 4 := Option.some.inj h.correct
  contradiction

end Tests.LibcBody
