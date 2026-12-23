import LeanC.Contract.Traversal
import LeanC.Contract.Arguments
import LeanC.Contract.Refinement

/-! Behavioral contracts for isolated counted calls on valid slices.
Publication identifies the implementation. Invocation binds the actual
operands to the live slices and initial state before pricing this use. -/

namespace LeanC.Contracts.Counted

open BoundedScan Clight Clight.IntegerModel Native Native.Heap LibcScan

/-- Keep the slice data even when two allocations have the same bytes
and hence the same reference behavior. All slices use one source heap. -/
inductive Source (h : CHeap scalarTarget) (w : Contents) :
    (op : Traversal) → {n : Nat} → {S A : Type} →
    Contract Unit (Option (Fin n × A)) S Empty (List Nat) → Traversals n S A → Type
  | search {n start : Nat} {count : Int}
      {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩} {xs : Bytes n}
      (ok : ValidContents h w) (a : LibcDifference.Slice w ref start xs) :
      Source h w .search
        ((traversalSpec Traversal.search.expr (LibcLoop.inv xs) (matchByte xs)).activation
          Traversal.search.params)
        (traversals (LibcLoop.inv xs) (LibcLoop.body ref xs start))
  | compare {n start off : Nat} {count count' : Int}
      {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩}
      {other : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count'⟩} {xs ys : Bytes n}
      (ok : ValidContents h w) (a : LibcDifference.Slice w ref start xs)
      (b : LibcDifference.Slice w other off ys) :
      Source h w .compare
        (((traversalSpec Traversal.compare.expr LibcDifference.inv
          (fun _ => LibcScan.difference xs ys)).keeping 1).activation Traversal.compare.params)
        (traversals LibcDifference.inv (LibcDifference.body w ref other start off))

variable {h : CHeap scalarTarget} {w : Contents}
variable {op : Traversal} {n : Nat} {S A : Type}
    {canonical : Contract Unit (Option (Fin n × A)) S Empty (List Nat)}
    {runs : Traversals n S A}
variable {scope : List Type} {α : Type} [IsCType α]

/-- Interpret the same saved tuple as the admitted traversal. The
needle is the initial state of the search specification. -/
def Source.Evaluates (s : Source h w op canonical runs) (frame : Arguments.Frame)
    (call : CExpr (ScopedDraft scope) α) : S → Prop :=
  match s with
  | .search (ref := ref) (start := start) _ _ =>
    fun needle => Arguments.Search frame call ref start needle n
  | .compare (ref := ref) (start := start) (other := other) (off := off) _ _ _ =>
    fun _ => Arguments.Compare frame call ref start other off n

variable {required : Contract Unit (Option (Fin n × A)) S Empty (List Nat)}
    {source : Source h w op canonical runs} {limits : Nat → ScopedDraft op.scope}
    {frame : Arguments.Frame} {call : CExpr (ScopedDraft scope) α} {initial : S}

theorem Source.checked (s : Source h w op canonical runs) (proof : op.Correct limits n) :
    CContext.Satisfies (limits n) canonical (fun _ _ => False) runs op.work op.cells (op.price n) := by
  cases s with
  | search _ a => exact proof _ _ a.1
  | compare ok a b => exact proof ok a b

theorem Source.domain (s : Source h w op canonical runs) : ∃ state, canonical.requires () state := by
  cases s with
  | search ok a => exact ⟨0,(by decide : InRange .s32 0),a.length,a.range ok⟩
  | compare => exact ⟨(),trivial⟩

theorem Source.Evaluates.entry (args : source.Evaluates frame call initial) :
    canonical.requires () initial := by
  cases source with
  | search ok a => exact ⟨Arguments.Search.needle args,a.length,a.range ok⟩
  | compare => trivial

theorem Source.Evaluates.count (args : source.Evaluates frame call initial) :
    ∃ term, SizedCall.argument call op.count.val term frame.integers n := by
  cases source with
  | search => exact Arguments.Search.count args
  | compare => exact Arguments.Compare.count args

variable {p : CProgram.{u}} {site : CallSite}

/-- The slice witness fixes the source observations. Publication hides the
provider's admission context while retaining its exact definition at the
site. The behavioral obligation is independent of price matching. -/
structure Published (p : CProgram.{u}) (site : CallSite) (_source : Source h w op canonical runs)
    (required : Contract Unit (Option (Fin n × A)) S Empty (List Nat)) : Prop where
  stored : ∃ limits, ∃ ready : op.Ready limits,
    programFindFunc p site.slot = some (.withTraversal op ready) ∧
      funcMatchesCall (CFunc.withTraversal.{u} op ready)
        site.signature site.declaredTime site.declaredMem
  promise : canonical.Refines required (fun _ _ => False)

theorem publish (s : Source h w op canonical runs) {ready : op.Ready limits}
    (found : programFindFunc p site.slot = some (.withTraversal op ready))
    (same : funcMatchesCall (CFunc.withTraversal.{u} op ready)
      site.signature site.declaredTime site.declaredMem)
    (rel : canonical.Refines required (fun _ _ => False)) :
    Published p site s required :=
  ⟨⟨limits,ready,found,same⟩,rel⟩

namespace Published
theorem refine {next : Contract Unit (Option (Fin n × A)) S Empty (List Nat)}
    (pub : Published p site source required)
    (rel : required.Refines next (fun _ _ => False)) : Published p site source next :=
  ⟨pub.stored,Contract.Refines.trans pub.promise rel⟩

theorem holds (pub : Published p site source required) :
    Holds required (fun _ _ => False) runs op.work op.cells := by
  obtain ⟨_,ready,_,_⟩ := pub.stored
  exact ((source.checked (op.correct ready n)).refine pub.promise).toHolds

theorem domain (pub : Published p site source required) : ∃ state, required.requires () state := by
  obtain ⟨_,ready,_,_⟩ := pub.stored
  obtain ⟨state,ok⟩ := source.domain
  exact ⟨state,(Contract.Refines.domain pub.promise (source.checked (op.correct ready n)).toHolds () state).mp ok⟩

end Published

variable {R : Type} [CResourceType R] [CResource R] {ctx : ScopedDraft scope}
    {time cells : Nat} {model : SourceCharges R} {law : SourceLaw R} {limit : R}

/-- Full source admission of one use. The frame, invocation and length
are shared by the argument evaluation and the original size rule. -/
structure VerifiedInvocation (p : CProgram.{u}) (site : CallSite)
    (source : Source h w op canonical runs)
    (required : Contract Unit (Option (Fin n × A)) S Empty (List Nat))
    (frame : Arguments.Frame) (initial : S) (ctx : ScopedDraft scope)
    (call : CExpr (ScopedDraft scope) α) (time cells : Nat)
    (model : SourceCharges R) (law : SourceLaw R) (limit : R) : Prop where
  spec : ProgramMeetsSpec p
  published : Published p site source required
  arguments : source.Evaluates frame call initial
  charged : ∃ term, SizedCall.Checked ctx call site op.price op.count.val term frame.integers
    n time cells model law limit

/-- Derive the count witness from the tuple. The original operand and
dispatch charges and every previous requirement still have to fit. -/
theorem Published.invoke (pub : Published p site source required)
    (spec : ProgramMeetsSpec p) (args : source.Evaluates frame call initial)
    (single : exprCalls call = [site])
    (paid : CExpr.ResourceProof (SizedCall.budget ctx site op.price n time cells model law limit) call)
    (covered : (SizedCall.budget ctx site op.price n time cells model law limit).coversCall
        scope site (op.price n)) :
    VerifiedInvocation p site source required frame initial ctx call time cells model law limit := by
  obtain ⟨term,count⟩ := args.count
  exact ⟨spec,pub,args,term,single,count,paid,covered⟩

/-- Recover the specification on the admitted domain and a run at
the actual initial state, with the price and path bounds at that count. -/
theorem VerifiedInvocation.guarantees
    (use : VerifiedInvocation p site source required frame initial ctx call time cells model law limit) :
    Holds required (fun _ _ => False) runs op.work op.cells ∧
      (∃ r, runs r ∧ r.input = () ∧ r.initial = initial) ∧
      (use.spec.prices model n).invoke scope site = op.price n model ∧
      (call.usage n).Fits time cells ∧
      (CExpr.operationPaths law (SizedCall.quote site.slot op.price id n model) call none).Fits limit := by
  obtain ⟨_,ready,found,same⟩ := use.published.stored
  obtain ⟨_,charged⟩ := use.charged
  obtain ⟨_,price,correct⟩ := charged.registered use.spec found same
  have checked := source.checked correct
  have spec := checked.toHolds.refine use.published.promise
  have domain := Contract.Refines.domain use.published.promise checked.toHolds () initial
  exact ⟨spec,spec.covers () initial (domain.mp use.arguments.entry),price,charged.fits⟩

end LeanC.Contracts.Counted
