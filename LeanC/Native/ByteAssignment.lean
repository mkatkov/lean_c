import LeanC.Native.Iteration
import LeanC.Native.TransferHistory

/-! Scalar stores in counted loops. Addresses and operands are evaluated
in the current memory, even if the source invariant refers to a snapshot.
The assignment rule itself is independent of the traversal. -/
namespace LeanC.Native.Heap
open LeanC.Native.Resource LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.ObjectModel LeanC.Clight.IntegerModel LeanC.Clight.ScalarModel
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {h : CHeap scalarTarget} {ids : Blocks} {d : ScalarDecl} {count z : Int}
    {contents : Contents} {ge : genv} {xi : ExternalCalls} {fn : function} {k : cont}
    {e : env} {le : temp_env} {m : mem} {lhs rhs : expr}

/-- A direct store entails the same heap effect as a call to a writer,
with no intervening frame changes. The continuation can also observe
the exact store and unchanged temporary environment. -/
theorem Agrees.assign {scope : List Type} {ctx : ScopedDraft scope} {extras : Rules ctx.rs}
    [Supports storeHistory extras ctx.store] {size : Nat} {v : val} {post : Post}
    (agree : Agrees h contents ids m) (world : Realizes h ids m)
    (ref : CDynamicMemoryBlock h ⟨d,count⟩) (cell : Fin count.toNat)
    (range : scalarRange d.kind z)
    (place : ExactLocation ge e le m lhs (ids ref.id) (sizeWord (offset d cell.val)) .Full)
    (ty : typeof lhs = scalarExprType d)
    (arg : ExactValue ge e le m rhs v)
    (cast : Cop.sem_cast v (typeof rhs) (scalarExprType d) m = some (scalarDatum d.kind z))
    (finish : ∀ after, Store ids m ref cell z after →
      WriteThrough.Effect ids ref cell contents z m after → post E0 le after) :
    Executes (required extras) (withExtras oneStepCosts ctx.store) size xi ge fn k e le m
      (.Sassign lhs rhs) post := by
  obtain ⟨after,store,kept,updated⟩ := agree.initialize world ref cell range
  have effect : WriteThrough.Effect ids ref cell contents z m after :=
    ⟨⟨m,after,Mem.unchanged_on_refl _ _,store,Mem.unchanged_on_refl _ _⟩,kept,updated⟩
  refine Executes.store (ctx := ctx) (extras := extras) store ?_ (finish after store effect) size
  refine assign_step (chunk := scalarChunk d.kind) (x := scalarDatum d.kind z)
    place ?_ arg ?_ ?_ xi fn k
  · rw [ty]
    exact (layout_exact ge.genv_cenv d).2.2.2.1
  · rw [ty]
    exact cast
  · rw [world.unsigned ref (Nat.le_of_lt cell.isLt)]
    exact store

open Copy (remaining)

/-- A family of scalar assignments. The same code serves all indices.
The client proves that its operand expressions select the next location
and value, and transports its own invariant across the resulting store.
It can keep a frame condition on bytes absent from the source contents. -/
theorem Agrees.assignLoopRecorded {n : Nat} {slot : ident} {extent ptr : expr}
    {inv : Nat → Contents → mem → Prop}
    (agree : Agrees h contents ids m) (world : Realizes h ids m)
    (ref : CDynamicMemoryBlock h ⟨d,count⟩) (cell : Fin n → Fin count.toNat)
    (value : Fin n → Int) (range : ∀ i, scalarRange d.kind (value i))
    (fits : InRange .u64 n) (extTy : typeof extent = intType .u64)
    (ext : ∀ i, i ≤ n → ∀ now w, inv i now w → Realizes h ids w → Agrees h now ids w →
      ExactValue ge e (remaining le slot i) w extent (intValue .u64 n))
    (rhsTy : typeof rhs = scalarExprType d)
    (operands : ∀ (i : Fin n) now w, inv i.val now w → Realizes h ids w → Agrees h now ids w →
      ExactValue ge e (remaining le slot i.val) w ptr (ptrValue d (ids ref.id) (cell i).val) ∧
      ExactValue ge e (remaining le slot i.val) w rhs (scalarDatum d.kind (value i)))
    (advance : ∀ (i : Fin n) now w after, inv i.val now w →
      Store ids w ref (cell i) (value i) after →
      WriteThrough.Effect ids ref (cell i) now (value i) w after →
      inv (i.val+1) (Heap.write now ref (cell i) (value i)) after)
    (start : inv 0 contents m) :
    ExecutesRecorded standard (Iteration.bounds ⟨fun _ => 1⟩ CResource.zero) n xi ge fn k e le m
      (Iteration.code slot extent (.Sassign (Pointer.loadCode d ptr) rhs))
      (fun xs out after => (events xs = E0 ∧ out = remaining le slot n ∧ Realizes h ids after ∧
        ∃ final, inv n final after ∧ Agrees h final ids after) ∧
        WriteThrough.Records ge ids ref xs (List.ofFn fun i => ((ref.id,(cell i).val),value i))) := by
  let I := fun i tr l w => tr = E0 ∧ l = le ∧ Realizes h ids w ∧ ∃ now, inv i now w ∧ Agrees h now ids w
  have body : Iteration.StepRecorded standard oneStepCosts n n xi ge fn e slot
      (.Sassign (Pointer.loadCode d ptr) rhs) I (WriteThrough.Records ge ids ref)
      (fun i => ((ref.id,(cell i).val),value i)) := by
    rintro i _ l w ⟨rfl,same,live,now,ok,known⟩ c
    subst l
    obtain ⟨addr,arg⟩ := operands i now w ok live known
    have place := Static.deref_exact (scalarExprType d) addr
    have cast := scalar_cast d (range i) w
    rw [scalar_unqualified] at cast
    have one : Executes standard oneStepCosts n xi ge fn c e (remaining le slot i.val) w
        (.Sassign (Pointer.loadCode d ptr) rhs) (fun tr out after =>
          tr = E0 ∧ out = remaining le slot i.val ∧ Store ids w ref (cell i) (value i) after ∧
          WriteThrough.Effect ids ref (cell i) now (value i) w after) := by
      refine Agrees.assign (ctx := emptyDraft) (extras := .nil) known live ref (cell i) (range i)
        place rfl arg ?_ (fun _ stored effect => ⟨rfl,rfl,stored,effect⟩)
      rw [rhsTy]
      exact cast
    apply Total.weaken (Total.record one)
    rintro xs _ ⟨actual,⟨_,after,rfl,silent,rfl,stored,effect⟩,bound⟩
    have singleton : xs = [(E0,.State fn .Sskip c e (remaining le slot i.val) after)] := by
      have len : xs.length ≤ 1 := (standard_iff.mp bound).time
      cases xs with
      | nil => cases (show state.State _ _ _ _ _ _ = _ from actual)
      | cons edge rest =>
        obtain ⟨tr,last⟩ := edge
        have empty : rest = [] := by simpa using len
        subst rest
        have eq := actual.2
        rw [Actual] at eq
        subst last
        change CompCert4Lean.Common.Events.Eapp tr E0 = E0 at silent
        rw [CompCert4Lean.Common.Events.E0_right] at silent
        subst tr
        rfl
    subst xs
    exact ⟨⟨_,after,rfl,⟨le,rfl,rfl,rfl,effect.world,_,advance i now w after ok stored effect,
      effect.agree⟩,WriteThrough.Records.single live place arg stored effect.initialized⟩,bound⟩
  have run := Iteration.runRecorded (k := k) (inv := I) (standard_tick n) fits extTy
    (fun i hi _ l w ok => by
      obtain ⟨_,rfl,live,now,good,known⟩ := ok
      exact ext i hi now w good live known)
    WriteThrough.Records.quiet WriteThrough.Records.append body
    (le := le) (m := m) ⟨rfl,rfl,world,contents,start,agree⟩
  unfold oneStepCosts at run
  rw [Iteration.cost_standard] at run
  apply Total.weaken run
  rintro _ _ ⟨⟨out,after,rfl,⟨next,eq,silent,same,live,final,ok,known⟩,seen⟩,bound⟩
  subst next
  exact ⟨⟨out,after,rfl,⟨silent,eq,live,final,ok,known⟩,seen⟩,standard_iff.mpr (standard_iff.mp bound)⟩

/-- Specialize to clients that only observe the final state. -/
theorem Agrees.assignLoop {n : Nat} {slot : ident} {extent ptr : expr}
    {inv : Nat → Contents → mem → Prop}
    (agree : Agrees h contents ids m) (world : Realizes h ids m)
    (ref : CDynamicMemoryBlock h ⟨d,count⟩) (cell : Fin n → Fin count.toNat)
    (value : Fin n → Int) (range : ∀ i, scalarRange d.kind (value i))
    (fits : InRange .u64 n) (extTy : typeof extent = intType .u64)
    (ext : ∀ i, i ≤ n → ∀ now w, inv i now w → Realizes h ids w → Agrees h now ids w →
      ExactValue ge e (remaining le slot i) w extent (intValue .u64 n))
    (rhsTy : typeof rhs = scalarExprType d)
    (operands : ∀ (i : Fin n) now w, inv i.val now w → Realizes h ids w → Agrees h now ids w →
      ExactValue ge e (remaining le slot i.val) w ptr (ptrValue d (ids ref.id) (cell i).val) ∧
      ExactValue ge e (remaining le slot i.val) w rhs (scalarDatum d.kind (value i)))
    (advance : ∀ (i : Fin n) now w after, inv i.val now w →
      Store ids w ref (cell i) (value i) after →
      WriteThrough.Effect ids ref (cell i) now (value i) w after →
      inv (i.val+1) (Heap.write now ref (cell i) (value i)) after)
    (start : inv 0 contents m) :
    Executes standard (Iteration.bounds ⟨fun _ => 1⟩ CResource.zero) n xi ge fn k e le m
      (Iteration.code slot extent (.Sassign (Pointer.loadCode d ptr) rhs))
      (fun tr out after => tr = E0 ∧ out = remaining le slot n ∧ Realizes h ids after ∧
        ∃ final, inv n final after ∧ Agrees h final ids after) := by
  apply Total.weaken (Agrees.assignLoopRecorded (xi := xi) (fn := fn) (k := k)
    agree world ref cell value range fits extTy ext rhsTy operands advance start)
  rintro _ _ ⟨⟨out,after,rfl,done,_⟩,bound⟩
  exact ⟨⟨out,after,rfl,done⟩,bound⟩

end LeanC.Native.Heap
