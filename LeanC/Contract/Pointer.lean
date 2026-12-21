import LeanC.Contract
import LeanC.CallStore

/-! Substitution for pointer operands on one live heap root with a single
fixed-width writer. The caller specifies the facts needed by the next
operand. A replacement may establish more facts about the same heap. -/
namespace LeanC.Contracts.Pointer
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native
open LeanC.Native.IntegerCall LeanC.Native.Heap LeanC.Native.Heap.WriteThrough

variable {scope : List Type} {I : Type} {ctx : ScopedDraft scope}
    {κ : IntKind} {writer : FunctionRef scope (fixedDecl κ)}
    {root : CVarRef (ScopedDraft scope) (CPointerType (fixedDecl κ).type)}
    {inputs : I → IntegerBindings} {start : I → Nat}
    {heap : I → CHeap scalarTarget} {len : I → Int}
    {ref : ∀ i, CDynamicMemoryBlock (heap i) ⟨fixedDecl κ,len i⟩}
    {α : Type} [IsCType α] {term : CExpr (ScopedDraft scope) α}
    {initial final : I → Contents} {answer : Result κ I α}

/-- All known cells retain their values. An unknown cell can become known. -/
def More (small large : I → Contents) :=
  ∀ i g j z, small i g j = some z → large i g j = some z

theorem More.write {a b : I → Contents} (h : More a b)
    (cell : ∀ i, Fin (len i).toNat) (z : I → Int) :
    More (fun i => Heap.write (a i) (ref i) (cell i) (z i))
         (fun i => Heap.write (b i) (ref i) (cell i) (z i)) := by
  intro i g j x known
  simp only [Heap.write] at known ⊢
  split at known <;> rename_i test <;> simp only [test,↓reduceIte] at known ⊢
  · exact known
  · exact h i g j x known

/-- Strengthening the partial initial contents preserves the expression,
its answer and every destination, even inside pointer arithmetic. -/
theorem strengthen (ev : Evaluation writer root inputs ref start term initial final answer)
    {more : I → Contents} (ok : More initial more) :
    ∃ out, ∃ ev' : Evaluation writer root inputs ref start term more out answer,
      More final out ∧ ∀ i, ev'.destinations i = ev.destinations i := by
  induction ev generalizing more with
  | integer a => exact ⟨_,.integer a,ok,fun _ => rfl⟩
  | base => exact ⟨_,.base,ok,fun _ => rfl⟩
  | read _ known ih =>
    obtain ⟨_,p,h,logs⟩ := ih ok
    exact ⟨_,.read p (fun i => h i _ _ _ (known i)),h,logs⟩
  | shift _ _ step bound left right =>
    obtain ⟨_,p,h,l⟩ := left ok
    obtain ⟨_,a,k,r⟩ := right h
    exact ⟨_,.shift p a step bound,k,fun i => by simp only [Evaluation.destinations,l,r]⟩
  | @call _ _ _ _ _ z cell _ _ left right =>
    obtain ⟨_,p,h,l⟩ := left ok
    obtain ⟨_,a,k,r⟩ := right h
    refine ⟨_,.call (cell := cell) p a,k.write cell z,fun i => ?_⟩
    simp only [Evaluation.destinations,l,r]

/-- A writer only changes cells on its own generation at listed indices. -/
theorem frame (ev : Evaluation writer root inputs ref start term initial final answer)
    (i : I) (g j : Nat) (safe : g ≠ (ref i).id ∨ j ∉ ev.destinations i) :
    final i g j = initial i g j := by
  induction ev with
  | integer | base => rfl
  | read _ _ ih => exact ih safe
  | shift _ _ _ _ left right =>
    simp only [Evaluation.destinations,List.mem_append] at safe
    exact (right (by grind)).trans (left (by grind))
  | call _ _ left right =>
    simp only [Evaluation.destinations,List.mem_append,List.mem_singleton] at safe
    simp only [Heap.write]
    rw [ite_eq_right (by grind)]
    exact (right (by grind)).trans (left (by grind))

variable {p : CExpr (ScopedDraft scope) (CPointerType (fixedDecl κ).type)}
    {a : CExpr (ScopedDraft scope) (fixedDecl κ).type}
    {mid required : I → Contents} {pos : I → Nat} {z : I → Int}

abbrev Spec (I : Type) := Contract I Nat Contents Nat (List Nat)

def runs (ptr : Evaluation writer root inputs ref start p initial mid (.address pos)) :
    Behavior I Nat Contents (List Nat) :=
  fun r => ∃ i, r = ⟨i,initial i,pos i,mid i,ptr.destinations i⟩

/-- Source contract and charges for this address computation. Its admission
separately proves root readiness, valid contents and the writer price. -/
abbrev Checks (c : Spec I)
    (ptr : Evaluation writer root inputs ref start p initial mid (.address pos)) :=
  CContext.Satisfies ctx c (fun js j => j ∈ js) (runs ptr)
    (p.resource CExpr.work) (p.resource CExpr.scratch) (p.operationCharges none)

/-- The caller reasons once from the advertised postcondition and frame.
An implementation may leave additional known cells. Its entire invocation
must still be paid for in this context, including the writer body. -/
theorem substitute {budget : ScopedDraft scope} {c : Spec I} (cell : ∀ i, Fin (len i).toNat)
    (arg : Evaluation writer root inputs ref start a required final (.number z))
    (join : ∀ i x t, c.ensures i (initial i) x t →
      (∀ g j, g ≠ (ref i).id ∨ ¬ c.modifies i (initial i) j → t g j = initial i g j) →
      x = (cell i).val ∧ ∀ g j y, required i g j = some y → t g j = some y)
    (ptr : Evaluation writer root inputs ref start p initial mid (.address pos))
    (ready : ptr.Admitted budget) (checked : Checks (ctx := budget) c ptr)
    (paid : CExpr.ResourceProof ctx (invokeAt writer p a))
    (covered : ctx.coversCall scope (site writer) (charges (fixedDecl κ))) :
    ∃ out, ∃ call : Evaluation writer root inputs ref start (invokeAt writer p a) initial
      (fun i => Heap.write (out i) (ref i) (cell i) (z i)) (.number z),
      call.Admitted ctx ∧ More final out ∧
      ∀ i, call.destinations i = ptr.destinations i ++ arg.destinations i ++ [(cell i).val] := by
  have both := fun i => join i (pos i) (mid i) (checked.ensures _ ⟨i,rfl⟩)
    (fun g j safe => frame ptr i g j (safe.imp_right fun h mem =>
      h (checked.modifies _ ⟨i,rfl⟩ j mem)))
  obtain ⟨out,actual,more,logs⟩ := strengthen arg (more := mid) (fun i => (both i).2)
  have eq : pos = fun i => (cell i).val := funext fun i => (both i).1
  subst pos
  exact ⟨out,.call (cell := cell) ptr actual,⟨ready.rootReady,ready.valid,paid,covered⟩,
    more,fun i => by simp only [Evaluation.destinations,logs]⟩

variable
    {ptr : Evaluation writer root inputs ref start p initial mid (.address pos)}
    {c : Spec I}

/-- Pay for the fixed value operand and writer using their derived charges.
The pointer contract gives a uniform allowance for every replacement.
This proves the numeric obligation of `substitute`. -/
theorem invocation_resources
    (checked : Checks (ctx := ctx) c ptr)
    (a : CExpr (ScopedDraft scope) (fixedDecl κ).type) (work space : Nat → Nat)
    (enough : ∀ n,
      c.time n + exprTimeFn a n + time (fixedDecl κ) n + 1 ≤ work n ∧
      max (c.memory n) (max (exprMemFn a n) (cells (fixedDecl κ) n)) ≤ space n) :
    CExpr.ResourceProof ((ScopedDraft.empty scope).requiring
      (fun w m => ∀ n, w.val n ≤ work n ∧ m.val n ≤ space n)) (invokeAt writer p a) := by
  refine .derive ((ScopedDraft.standardAdmits_iff _ _).mpr ⟨trivial,fun n => ?_⟩) trivial
  have bounds := checked.bounds n
  rw [(p.standard n).1,(p.standard n).2] at bounds
  change exprTimeFn p n + (exprTimeFn a n + 0) + time (fixedDecl κ) n + 1 ≤ work n ∧
    max (exprMemFn p n) (max (exprMemFn a n) (cells (fixedDecl κ) n)) ≤ space n
  have := enough n
  omega

/-- The writer price is installed once for all uses at this slot. No
associativity assumption on the additional resource is needed. -/
theorem limit_invocation {R : Type} [CResourceType R] [CResource R]
    (base : SourceCharges R) (law : SourceLaw R) (price cap : R)
    {call : Evaluation writer root inputs ref start (invokeAt writer p a) initial final (.number z)}
    (ready : call.Admitted ctx)
    (left : law.covers (p.operationCharges none (prices writer base)) price)
    (enough : law.covers (CResource.seqCombine price
      (CResource.seqCombine (a.operationCharges none (prices writer base))
        (CResource.seqCombine (charges (fixedDecl κ) base) base.dispatch))) cap) :
    call.Admitted (ctx.limiting (prices writer base) law cap) := by
  apply (ready.limiting_iff base law cap).mpr
  rw [show charges (fixedDecl κ) base = (prices writer base).invoke scope (site writer) from
    priced writer base] at enough
  exact law.trans (law.seq left (law.refl _)) enough

end LeanC.Contracts.Pointer
