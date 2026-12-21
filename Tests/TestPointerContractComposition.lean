import LeanC.Contract.Sequence
import Tests.TestPointerBudget

/-! Which clauses can a caller of the fixed-width pointer writer prove
once, even when two interchangeable addresses have different effects? -/
namespace TestPointerContractComposition
open LeanC LeanC.Contracts LeanC.Contracts.Pointer LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native
open LeanC.Native.IntegerCall LeanC.Native.Heap LeanC.Native.Heap.WriteThrough
open LeanC.Contracts.Composition (writes)

section
variable {scope : List Type} {I : Type} {ctx budget : ScopedDraft scope}
    {κ : IntKind} {writer : FunctionRef scope (fixedDecl κ)}
    {root : CVarRef (ScopedDraft scope) (CPointerType (fixedDecl κ).type)}
    {inputs : I → IntegerBindings} {start : I → Nat}
    {heap : I → CHeap scalarTarget} {len : I → Int}
    {ref : ∀ i, CDynamicMemoryBlock (heap i) ⟨fixedDecl κ,len i⟩}
    {p : CExpr (ScopedDraft scope) (CPointerType (fixedDecl κ).type)}
    {a : CExpr (ScopedDraft scope) (fixedDecl κ).type}
    {initial mid required final out : I → Contents} {pos : I → Nat} {z : I → Int}
    {ptr : Evaluation writer root inputs ref start p initial mid (.address pos)}
    {c : Spec I}

abbrev Extra (I : Type) := Clause I Int Contents (List Nat)

def allowed (c : Spec I) (cell : ∀ i, Fin (len i).toNat)
    (arg : Evaluation writer root inputs ref start a required final (.number z))
    (i : I) (s : Contents) (j : Nat) :=
  c.modifies i s j ∨ j ∈ arg.destinations i ∨ j = (cell i).val

/-- No implementation of the address occurs in this specification.
The final write uses the saved address even when the value operand
overwrites the cell that supplied the selector. -/
def invocation (c : Spec I) (cell : ∀ i, Fin (len i).toNat)
    (arg : Evaluation writer root inputs ref start a required final (.number z))
    (extra : List (Extra I)) : Composition.Spec I Contents Nat where
  requires := c.requires
  ensures i s x t := x = z i ∧
    (∀ g j y, Heap.write (final i) (ref i) (cell i) (z i) g j = some y → t g j = some y) ∧
    (∀ g j, g ≠ (ref i).id ∨ ¬ allowed c cell arg i s j → t g j = s g j)
  modifies := allowed c cell arg
  history r := ∃ x t log,
    c.ensures r.input r.initial x t ∧
    c.history ⟨r.input,r.initial,x,t,log⟩ ∧
    r.history = log ++ arg.destinations r.input ++ [(cell r.input).val]
  time n := c.time n + exprTimeFn a n + time (fixedDecl κ) n + 1
  memory n := max (c.memory n) (max (exprMemFn a n) (cells (fixedDecl κ) n))
  extensions := extra

def actual (run : Evaluation writer root inputs ref start a initial out (.number z)) :
    Composition.Runs I Contents Nat :=
  fun r => ∃ i, r = ⟨i,initial i,z i,out i,run.destinations i⟩

abbrev Verified (ctx : ScopedDraft scope) (spec : Composition.Spec I Contents Nat)
    (run : Evaluation writer root inputs ref start a initial out (.number z)) :=
  CContext.Satisfies ctx spec writes (actual run)
    (a.resource CExpr.work) (a.resource CExpr.scratch) (a.operationCharges none)

/-- On a witness from Pointer.substitute, the exact remaining obligations
are the extension clauses on this invocation's own set of runs. -/
theorem verified_iff (cell : ∀ i, Fin (len i).toNat)
    (arg : Evaluation writer root inputs ref start a required final (.number z))
    (checked : Checks (ctx := budget) c ptr)
    {call : Evaluation writer root inputs ref start (invokeAt writer p a) initial
      (fun i => Heap.write (out i) (ref i) (cell i) (z i)) (.number z)}
    (ready : call.Admitted ctx) (more : More final out)
    (logs : ∀ i, call.destinations i = ptr.destinations i ++ arg.destinations i ++ [(cell i).val])
    (extra : List (Extra I)) :
    Verified ctx (invocation c cell arg extra) call ↔ ∀ q ∈ extra, q (actual call) := by
  refine ⟨fun h => h.extensions,fun clauses => ?_⟩
  have permitted (i : I) (j : Nat) (atCell : j ∈ call.destinations i) :
      allowed c cell arg i (initial i) j := by
    rw [logs] at atCell
    simp only [List.mem_append,List.mem_singleton] at atCell
    rcases atCell with (first | second) | last
    · exact .inl (checked.modifies _ ⟨i,rfl⟩ j first)
    · exact .inr (.inl second)
    · exact .inr (.inr last)
  refine CContext.satisfies_expr_iff.mpr ⟨ready.resources,⟨?_,?_,?_,?_,?_,?_,clauses⟩⟩
  · intro i s start
    obtain ⟨_,⟨j,rfl⟩,rfl,rfl⟩ := checked.covers i s start
    exact ⟨_,⟨j,rfl⟩,rfl,rfl⟩
  · rintro _ ⟨i,rfl⟩
    exact checked.allowed _ ⟨i,rfl⟩
  · rintro _ ⟨i,rfl⟩
    exact ⟨rfl,more.write (ref := ref) cell z i,fun g j safe =>
      frame call i g j (safe.imp_right fun h mem => h (permitted i j mem))⟩
  · rintro _ ⟨i,rfl⟩
    exact permitted i
  · rintro _ ⟨i,rfl⟩
    exact ⟨_,_,_,checked.ensures _ ⟨i,rfl⟩,checked.history _ ⟨i,rfl⟩,logs i⟩
  · exact (invocation_resources checked a _ _ (fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩)).accepted.2


/-- A sufficient rule for any replacement satisfying the address contract.
Use the actual joint admission, including previously installed resources. -/
theorem compose (cell : ∀ i, Fin (len i).toNat)
    (arg : Evaluation writer root inputs ref start a required final (.number z))
    (join : ∀ i x t, c.ensures i (initial i) x t →
      (∀ g j, g ≠ (ref i).id ∨ ¬ c.modifies i (initial i) j → t g j = initial i g j) →
      x = (cell i).val ∧ ∀ g j y, required i g j = some y → t g j = some y)
    (ready : ptr.Admitted budget) (checked : Checks (ctx := budget) c ptr)
    (paid : CExpr.ResourceProof ctx (invokeAt writer p a))
    (covered : ctx.coversCall scope (site writer) (charges (fixedDecl κ)))
    (extra : List (Extra I))
    (shared : ∀ q ∈ extra, Hereditary q ∧ q (Sequence.permitted (invocation c cell arg []))) :
    ∃ out : I → Contents, ∃ call : Evaluation writer root inputs ref start (invokeAt writer p a) initial
      (fun i => Heap.write (out i) (ref i) (cell i) (z i)) (.number z),
      call.Admitted ctx ∧ Verified ctx (invocation c cell arg extra) call ∧
      ∀ i, call.destinations i = ptr.destinations i ++ arg.destinations i ++ [(cell i).val] := by
  obtain ⟨out,call,h,more,logs⟩ := substitute cell arg join ptr ready checked paid covered
  have check := verified_iff cell arg checked h more logs
  have plain := (check []).mpr (by intro q mem; cases mem)
  refine ⟨out,call,h,(check extra).mpr ?_,logs⟩
  intro q mem
  obtain ⟨closed,holds⟩ := shared q mem
  exact closed _ _ (Sequence.subset plain.toHolds) holds

end

open TestPointerSubstitution TestPointerBudget Examples.WriteThrough Examples.WriteThrough.Effects
open Examples.NativeHeap

/-- A relation between two executions, independent of which address
implementation was used. -/
def depends : Extra Data := fun rs =>
  ∀ r, rs r → ∀ s, rs s → payload r.input = payload s.input → r.result = s.result

def three : Extra Data := fun rs => ∀ r, rs r → r.history.length = 3

theorem shared :
    Hereditary depends ∧ depends (Sequence.permitted (invocation spec dest overwrite [])) := by
  constructor
  · exact fun _ _ sub h r hr s hs => h r (sub _ hr) s (sub _ hs)
  · exact fun r hr s hs eq => hr.2.1.1.trans (eq.trans hs.2.1.1.symm)

theorem comparison {p : CExpr (ScopedDraft scope) (CPointerType element.type)} {mid pos}
    (ptr : Computes p before mid (.address pos))
    (ready : ptr.Admitted (cap 23 2)) (checked : Checks (ctx := cap 23 2) spec ptr)
    (price : Examples.CopyIndex.countLaw.covers
      (p.operationCharges none (prices fn Computed.observations)) ⟨8⟩) :
    ∃ out, ∃ call : Computes (invokeAt fn p argument) before (post out) (.number payload),
      call.Admitted (budget 46 2 16) ∧
      Verified (budget 46 2 16) (invocation spec dest overwrite [depends]) call ∧
      (Verified (budget 46 2 16) (invocation spec dest overwrite [depends,three]) call ↔
        ∀ i, (ptr.destinations i).length = 1) := by
  obtain ⟨out,call,h,more,logs⟩ := instances.1 ptr ready checked price
  have check := verified_iff dest overwrite checked h more logs
  have plain := (check []).mpr (by intro q mem; cases mem)
  have ok : depends (actual call) := shared.1 _ _ (Sequence.subset plain.toHolds) shared.2
  refine ⟨out,call,h,(check _).mpr ?_,?_⟩
  · intro q mem
    simp only [List.mem_singleton] at mem
    exact mem.symm ▸ ok
  · refine (check _).trans ?_
    have count (i : Data) : (call.destinations i).length = (ptr.destinations i).length + 1 + 1 := by
      rw [logs,List.length_append,List.length_append]
      rfl
    constructor
    · intro hs i
      have eq : (call.destinations i).length = 3 := hs three (by simp) _ ⟨i,rfl⟩
      rw [count] at eq
      omega
    · intro one q mem
      simp at mem
      rcases mem with rfl | rfl
      · exact ok
      rintro _ ⟨i,rfl⟩
      exact (count i).trans (by rw [one])


/-- Both implementations satisfy the same invocation contract with a
relational result clause. Adding an exact three-write requirement
distinguishes their actual ordered histories. -/
theorem replacements :
    (∃ out, ∃ call : Computes (invokeAt fn address argument) before (post out) (.number payload),
      call.Admitted (budget 46 2 16) ∧
      Verified (budget 46 2 16) (invocation spec dest overwrite [depends]) call ∧
      Verified (budget 46 2 16) (invocation spec dest overwrite [depends,three]) call) ∧
    (∃ out, ∃ call : Computes replaced before (post out) (.number payload),
      call.Admitted (budget 46 2 16) ∧
      Verified (budget 46 2 16) (invocation spec dest overwrite [depends]) call ∧
      ¬ Verified (budget 46 2 16) (invocation spec dest overwrite [depends,three]) call) := by
  obtain ⟨_,_,_,a,b,c,d,e,f⟩ := instances
  obtain ⟨_,_,ready,ok,accept⟩ := comparison destination a b c
  obtain ⟨_,_,paid,rule,reject⟩ := comparison replacement d e f
  refine ⟨⟨_,_,ready,ok,accept.mpr (fun _ => rfl)⟩,⟨_,_,paid,rule,fun bad => ?_⟩⟩
  exact (by decide : 2 ≠ 1) (reject.mp bad (1,3))

end TestPointerContractComposition
