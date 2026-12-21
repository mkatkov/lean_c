import Examples.SourceCallStore
import LeanC.Native.HeapCallStore
import LeanC.Native.OperationSequence

/-! Can one replace an operand by any implementation of the same contract
while retaining a live result? This tests the frame in the public outcome
of nested writer evaluations, independently of the private emitter. -/
namespace TestContractSubstitution
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Resource
open LeanC.Native.IntegerCall LeanC.Native.Heap LeanC.Native.Heap.WriteThrough
open LeanC.Native.Heap.WriteThrough.Evaluation
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope : List Type} {I : Type u} {heap : I → CHeap scalarTarget} {len : I → Int}
    {κ : IntKind} {writer : FunctionRef scope (fixedDecl κ)}
    {root : CVarRef (ScopedDraft scope) (CPointerType (fixedDecl κ).type)}
    {inputs : I → IntegerBindings} {start : I → Nat}
    {ref : ∀ i, CDynamicMemoryBlock (heap i) ⟨fixedDecl κ,len i⟩}
    {α β : Type} [IsCType α] [IsCType β] {a : CExpr (ScopedDraft scope) α}
    {b : CExpr (ScopedDraft scope) β}
    {initial current final : I → Contents} {x : Result κ I α} {y : Result κ I β}
    {left : Evaluation writer root inputs ref start a initial current x}
    {right : Evaluation writer root inputs ref start b current final y}

/-- What the second operand's contract alone can guarantee. Require an
inhabited outcome so that preservation cannot hold vacuously. The caller
may rely on an earlier slot exactly when it belongs to the protected
frame, or the new result is the very same value in that slot. -/
theorem preserves_iff {ids i k mid changed last after j v}
    (saved : PTree.get (tempId j) mid = some v)
    (possible : right.Outcome ids i k mid changed last after) :
    (∀ out m, right.Outcome ids i k mid changed out m →
      PTree.get (tempId j) out = some v) ↔
      j < firstSlot scope k ∨
      (j = resultSlot scope k y ∧ datum (ids (ref i).id) i y = v) := by
  constructor
  · intro all
    by_cases below : j < firstSlot scope k
    · exact .inl below
    by_cases same : j = resultSlot scope k y
    · subst j
      exact .inr ⟨rfl,Option.some.inj (possible.held.symm.trans (all _ _ possible))⟩
    have erase : right.Outcome ids i k mid changed (PTree.remove (tempId j) last) after := by
      refine { possible with held := ?_, kept := ?_ }
      · exact (PTree.gro_proof last (fun eq => same (tempId_injective eq.symm))).trans possible.held
      · intro t lt
        exact (PTree.gro_proof last (fun eq => below ((show t = j from tempId_injective eq) ▸ lt))).trans
          (possible.kept t lt)
    have bad := all _ _ erase
    erw [PTree.grs_proof] at bad
    contradiction
  · rintro (below | ⟨rfl,rfl⟩) out m result
    · exact (result.kept j below).trans saved
    · exact result.held

/-- A level above the first operand suffices for every pair of writer
evaluations, regardless of how the second changes the selected cell.
The entry implication comes from composable source contents. -/
theorem substitute {ids i n k xi g e le m mid changed}
    (prior : left.entry ids i xi g e le m)
    (first : left.Outcome ids i n le m mid changed)
    (next : Evaluation writer root inputs ref start b current final y)
    (higher : n < k) :
    next.entry ids i xi g e mid changed ∧
    ∀ last after, next.Outcome ids i k mid changed last after →
      PTree.get (tempId (resultSlot scope n x)) last = some (datum (ids (ref i).id) i x) ∧
      PTree.get (tempId (resultSlot scope k y)) last = some (datum (ids (ref i).id) i y) ∧
      Agrees (heap i) (final i) ids after := by
  refine ⟨first.advance prior next,fun last after second => ?_⟩
  have below : resultSlot scope n x < firstSlot scope k := by
    cases x <;> simp only [resultSlot,firstSlot] <;> omega
  exact ⟨(second.kept _ below).trans first.held,second.held,second.agree⟩

/-- Address and number results always use distinct slots. That fact
alone does not protect the saved address from the second computation. -/
theorem address_saved_iff
    {p : CExpr (ScopedDraft scope) (CPointerType (fixedDecl κ).type)}
    {q : CExpr (ScopedDraft scope) (fixedDecl κ).type} {pos z}
    {ptr : Evaluation writer root inputs ref start p initial current (.address pos)}
    {arg : Evaluation writer root inputs ref start q current final (.number z)}
    {ids i n k le m mid changed last after}
    (first : ptr.Outcome ids i n le m mid changed)
    (second : arg.Outcome ids i k mid changed last after) :
    (∀ out mem', arg.Outcome ids i k mid changed out mem' →
      PTree.get (tempId (firstSlot scope n + 1)) out =
        some (ptrValue (fixedDecl κ) (ids (ref i).id) (pos i))) ↔ n < k := by
  refine Iff.trans (preserves_iff first.held second) ?_
  simp only [resultSlot,firstSlot]
  omega

section Selector
open Examples.WriteThrough Examples.WriteThrough.Effects

private theorem leftReady : destination.Admitted (CExpr.constantLimits Examples.WriteThrough.scope) :=
  destination.prepareConstant admitted.rootReady admitted.valid

private theorem rightReady : overwrite.Admitted (CExpr.constantLimits Examples.WriteThrough.scope) :=
  overwrite.prepareConstant admitted.rootReady (fun i =>
    (destination.sound i (admitted.inside i) (admitted.valid i)).1)

private def measure (_ : Data) := 3

private def pair :=
  Certified.sequence (leftReady.resources.seqConstant rightReady.resources)
    (leftReady.assign .nil measure leftReady.blocks)
    (rightReady.assign .nil measure leftReady.blocks)
    (leftReady.covered .nil measure)
    (fun _ _ _ _ _ _ ready _ _ _ out => out.2.advance ready overwrite)

/-- The independently delivered operands have joint admission. Every
execution has the intended memory change. Their depth-zero contracts
still permit losing the address saved by the first operand. The nested
emitter protects it by evaluating the second operand one level deeper. -/
theorem selector (i : Data) (f : function) (k : cont) :
    let ids := leftReady.blocks i
    let addr := tempId (firstSlot Examples.WriteThrough.scope 0 + 1)
    ∃ le m,
      destination.entry ids i Main.noProviders (globalenv leftReady.image) empty_env le m ∧
      Total Main.noProviders (globalenv leftReady.image) (.State f pair.val k empty_env le m)
        fun xs t => events xs = E0 ∧ ∃ mid changed last after,
          t = .State f .Sskip k empty_env last after ∧
          destination.Outcome ids i 0 le m mid changed ∧
          overwrite.Outcome ids i 0 mid changed last after ∧
          Initialized ids after (array i) (zero i) (payload i) ∧
          ¬ (∀ out mem', overwrite.Outcome ids i 0 mid changed out mem' →
              PTree.get addr out = PTree.get addr mid) := by
  intro ids addr
  obtain ⟨le,m,entry⟩ := leftReady.fromImage i Main.noProviders
  refine ⟨le,m,entry,?_⟩
  have run := pair.property.2.2.2.2.2 i Main.noProviders (globalenv leftReady.image)
    f k empty_env le m entry
  apply Total.weaken run
  rintro xs t ⟨⟨last,after,done,_,_,mid,changed,tr,⟨rfl,first⟩,rfl,second⟩,_⟩
  refine ⟨tr,mid,changed,last,after,done,first,second,
    second.agree _ _ (ite_eq_left ⟨rfl,rfl⟩),?_⟩
  intro all
  apply Nat.lt_irrefl 0
  exact (address_saved_iff first second).mp fun out mem' done =>
    (all out mem' done).trans first.held

end Selector
end TestContractSubstitution
