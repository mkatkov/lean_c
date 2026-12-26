import LeanC.Contract.ProcedurePairArguments
import LeanC.Program
import LeanC.Contract.SizedCall
import LeanC.Contract.RecordClientBehavior

/-! Quoting a procedure changes the caller's model at one slot. A
resolved procedure charges its own callees at their individual sizes.
The outer quote must not leak into any of those charges. -/
namespace LeanC
open CResource

variable {R : Type} [CResourceType R] [CResource R] (model : SourceCharges R)
    (calls : List Type → CallSite → R)

theorem Alternatives.price_congr {I : Type} (xs : Alternatives I) (charge : I → SourceCosts)
    (other : SourceCharges R) (same : ∀ i, charge i model = charge i other) :
    xs.price charge model = xs.price charge other := by
  unfold Alternatives.price
  have eq : (fun i acc => merge (charge i model) acc) =
      (fun i acc => merge (charge i other) acc) := by
    funext i
    rw [same i]
  rw [eq,same]

/-- A model with least upper bounds admits a uniform cap exactly when
each outcome fits it. This stronger property is optional. -/
theorem Alternatives.price_iff {I : Type} (xs : Alternatives I) (charge : I → SourceCosts)
    (law : SourceLaw R) (least : ∀ a b c, law.covers a c → law.covers b c →
      law.covers (merge a b) c) (limit : R) :
    law.covers (xs.price charge model) limit ↔
      ∀ i, law.covers (charge i model) limit := by
  refine ⟨fun paid i => law.trans (xs.covered law model charge i) paid,?_⟩
  intro each
  unfold price
  induction xs.rest with
  | nil => exact each _
  | cons i _ ih => exact least _ _ _ (each i) ih

theorem MemoryWriter.reprice (op : MemoryWriter) (n : Nat) :
    op.price n {model with invoke := calls} = op.price n model := by
  cases op with
  | fill | copy => rfl
  | move =>
    simp only [price,SourceCosts.activation,charges,MoveDirection.charges,SourceCosts.seq]
    rw [SizedCall.reprice_scan MoveDirection.expr rfl _ model calls]
    rfl

namespace RecordClient
variable {n : Nat}

theorem reprice (found : Option (Fin n)) :
    activation found {model with invoke := calls} = activation found model := by
  have search : Traversal.search.price n {model with invoke := calls} =
      Traversal.search.price n model :=
    SizedCall.reprice_activation Traversal.search.expr rfl 3 n model calls
  cases found with
  | none =>
    unfold activation SourceCosts.activation charges
    simp only [SizedCall.useCost,SizedCall.quote,id_eq]
    rw [search]
    rfl
  | some i =>
    unfold activation SourceCosts.activation charges
    simp only [SizedCall.useCost,SizedCall.quote,id_eq]
    rw [search,MemoryWriter.reprice model calls,MemoryWriter.reprice model calls,
      SizedCall.reprice_scan MoveDirection.expr rfl _ model calls]
    rfl

theorem price_stable (n : Nat) :
    procedure.price n {model with invoke := calls} = procedure.price n model :=
  Alternatives.price_congr _ (Alternatives.search n) activation _ (reprice model calls)

open Native.Heap
open LibcBuffer (byte)

/-- The identical contract and behavior can now be published before
the needle or hit is known. This holds for any admitted context and
any three imports satisfying the behavioral requirements. -/
theorem Publish.satisfies {ctx : Nat → Local} (paid : Publish ctx)
    {P : Providers} (pub : Published P) {h : CHeap scalarTarget} {dn : Int}
    (ref : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat) (xs : LibcScan.Bytes n) :
    CContext.Satisfies (ctx n) (spec ref start xs)
      ConsumeRecord.writes (runs P ref start xs) work cells (procedure.price n) :=
  ⟨holds (paid.ready n) pub ref start xs,(paid.ready n).accepted.2,paid.uniform n⟩

end RecordClient

namespace Procedure
variable {b : Procedure}

/-- The two forwarded operands, scalar expression and dispatch surround the activation selected
by the count operand. This equality follows from the expression fold. -/
theorem Pair.charge_eq {gs : List Type} {route : Route} (ref : Ref gs route)
    (arg : Argument gs) (n : Nat) :
    let scope := gs ++ RecordClient.formals
    charge ref b arg n model = seqCombine (model.variableAt scope gs.length)
      (seqCombine (arg.term.expr.resource (CExpr.localCharge model))
        (seqCombine (model.variableAt scope (gs.length + 2))
          (seqCombine (b.price n model) model.dispatch))) := by
  let scope := gs ++ RecordClient.formals
  let pay (x r : R) := seqCombine (model.variableAt scope gs.length)
    (seqCombine x
      (seqCombine (model.variableAt scope (gs.length + 2)) (seqCombine r model.dispatch)))
  let q := SizedCall.quote ref.toNat b.price id n model
  change pay (arg.term.expr.resource (CExpr.localCharge q)) (if ref.toNat = ref.toNat then b.price n model
    else model.invoke scope (site ref b)) =
      pay (arg.term.expr.resource (CExpr.localCharge model)) (b.price n model)
  rw [ite_eq_left rfl]
  exact congrArg (fun x => pay x _) (CExpr.resource_no_calls model q.invoke _ arg.term.no_calls)

theorem Pair.charge_stable {gs : List Type} {route : Route} (ref : Ref gs route)
    (arg : Argument gs) (n : Nat)
    (same : b.price n {model with invoke := calls} = b.price n model) :
    charge ref b arg n {model with invoke := calls} = charge ref b arg n model := by
  rw [charge_eq,charge_eq,same,CExpr.resource_no_calls model calls _ arg.term.no_calls]

theorem Invocation.price_stable {route : Route} (d : b.Invocation route) (n : Nat) :
    b.price n {model with invoke := calls} = b.price n model := by
  induction d generalizing n with
  | record => exact RecordClient.price_stable model calls n
  | fill => exact MemoryWriter.reprice model calls .fill n
  | @compose a b _ l r p _ _ ha hb =>
    apply Alternatives.price_congr _ (Pair.sizes n) (p.body a b).activation
    intro k
    simp only [activation,SourceCosts.activation,Pair.body,SourceCosts.seq]
    rw [Pair.charge_stable model calls p.first p.before n (ha n),
      Pair.charge_stable model calls p.second p.after k.val (hb k.val)]

end Procedure

namespace Procedure.Prepared
variable {b : Procedure}

theorem price_stable (p : b.Prepared) (n : Nat) :
    b.price n {model with invoke := calls} = b.price n model := by
  cases p with
  | transfer op _ => exact MemoryWriter.reprice model calls op n
  | threaded d => exact d.price_stable model calls n

/-- Recover the actual provider charge from a registry, at the size
of this invocation. All possible paths are covered by this one quote. -/
theorem registered (p : b.Prepared) {lib : CProgram.{u}} (ok : ProgramMeetsSpec lib)
    {slot : Nat} (found : programFindFunc lib slot = some (.withProcedure b p))
    (law : SourceLaw R) (scope : List Type) {n} (i : b.Outcome n) :
    law.covers (b.activation i model) ((ok.prices model n).invoke scope
      ⟨slot,b.signature,b.work.val,b.cells.val⟩) := by
  have price := ok.lookupPrice model n found .procedure scope
  exact (show b.price n model = _ from price.symm) ▸ b.covered law model i

open SizedCall Clight in
/-- Supply the checked actual count and preserve all original context
obligations. The extension sees the operand costs as well as the callee. -/
theorem checked_iff (p : b.Prepared) {scope : List Type} {α : Type} [IsCType α]
    {call : CExpr (ScopedDraft scope) α} {site : CallSite}
    {position n time cells : Nat} {term : IntegerTerm (ScopedDraft scope) (.fixed .u64)}
    {env : IntegerBindings} {ctx : ScopedDraft scope} {law : SourceLaw R} {limit : R}
    (single : exprCalls call = [site]) :
    Checked ctx call site b.price position term env n time cells model law limit ↔
      argument call position term env n ∧ CExpr.ResourceProof ctx call ∧
      ctx.coversCall scope site (b.price n) ∧
      exprTimeFn call n ≤ time ∧ exprMemFn call n ≤ cells ∧
      law.covers (useCost call site single b.price n model) limit :=
  checked_of_stable_iff single (p.price_stable model _ n)

end Procedure.Prepared

end LeanC
