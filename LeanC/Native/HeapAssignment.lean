import LeanC.Native.CertifiedPointer
import LeanC.Native.StoreResources

namespace LeanC.Native.Heap
open LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.ObjectModel LeanC.Clight.IntegerModel LeanC.Clight.ScalarModel
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Integers
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof
open LeanC.Clight.FloatModel
open CompCert4Lean.Common.AST (memory_chunk)
open CompCert4Lean.Common.Memdata (size_chunk align_chunk)
open CompCert4Lean.Common.Memtype (permission)
open CompCert4Lean.Common.Events (E0)

theorem assign_step {ge : genv} {e : env} {le : temp_env} {m after : mem} {a rhs : expr}
    {b : block} {o : ptrofs} {x y : val} {chunk : memory_chunk}
    (loc : ExactLocation ge e le m a b o .Full)
    (mode : access_mode (typeof a) = .By_value chunk)
    (arg : ExactValue ge e le m rhs y)
    (cast : Cop.sem_cast y (typeof rhs) (typeof a) m = some x)
    (stored : Mem.store chunk m b (Ptrofs.unsigned o) x = some after)
    (xi : CompCert4Lean.Common.ExternalCalls.ExternalCalls) fn k tr next :
    step1 xi ge (.State fn (.Sassign a rhs) k e le m) tr next ↔
      tr = E0 ∧ next = .State fn .Sskip k e le after := by
  constructor
  · intro run
    cases run with
    | step_assign _ _ _ _ _ _ _ _ _ _ _ _ _ place evaluated converted assigned =>
      obtain ⟨rfl, rfl, rfl⟩ := (loc _ _ _).mp place
      cases (arg _).mp evaluated
      cases Option.some.inj (cast.symm.trans converted)
      cases assigned with
      | assign_loc_value _ _ _ actual store =>
        cases mode.symm.trans actual
        cases Option.some.inj (stored.symm.trans store)
        exact ⟨rfl,rfl⟩
      | assign_loc_copy _ _ _ _ actual _ _ _ _ _ => cases mode.symm.trans actual
    | step_skip_or_continue_loop1 | step_skip_break_switch => simp_all
  · rintro ⟨rfl,rfl⟩
    exact .step_assign _ _ _ _ _ _ _ _ _ _ _ _ _ ((loc _ _ _).mpr ⟨rfl,rfl,rfl⟩)
      ((arg _).mpr rfl) cast (.assign_loc_value _ _ _ mode stored)

/-- A destination can be fresh storage. No initial load is assumed. -/
structure Destination (d : ScalarDecl) where
  heap : CHeap scalarTarget
  count : Int
  ref : CDynamicMemoryBlock heap ⟨d,count⟩
  index : Fin count.toNat
  contents : Contents
  ids : Blocks

variable {Γ : Type u} [CContext Γ] {d : ScalarDecl}

def Destination.ready (a : Destination d) (r : CVarRef Γ (CPointerType d.type))
    (le : temp_env) (m : mem) : Prop :=
  Realizes a.heap a.ids m ∧ Agrees a.heap a.contents a.ids m ∧
    PTree.get (tempId r.toNat) le = some (.Vptr (a.ids a.ref.id) (sizeWord (offset d a.index.val)))

def Destination.written (a : Destination d) (z : Int) (range : scalarRange d.kind z) : Input d :=
  ⟨a.heap, a.count, a.ref, write a.contents a.ref a.index z, a.index.val, z,
    read_write _ _ _ _, range⟩

theorem Destination.assign {a : Destination d} {r : CVarRef Γ (CPointerType d.type)}
    {ge : genv} {e : env} {le : temp_env} {m : mem} {rhs : expr} {y : val} {z : Int}
    (ready : a.ready r le m) (range : scalarRange d.kind z)
    (arg : ExactValue ge e le m rhs y)
    (cast : Cop.sem_cast y (typeof rhs) (scalarExprType d) m = some (scalarDatum d.kind z)) :
    ∃ after, Store a.ids m a.ref a.index z after ∧ Realizes a.heap a.ids after ∧
      Agrees a.heap (write a.contents a.ref a.index z) a.ids after ∧
      Matches r (a.written z range) le after ∧
      ∀ xi fn k tr next, step1 xi ge (.State fn (.Sassign (deref r) rhs) k e le m) tr next ↔
        tr = E0 ∧ next = .State fn .Sskip k e le after := by
  obtain ⟨world, agree, bound⟩ := ready
  obtain ⟨after, store, kept, updated⟩ := agree.initialize world a.ref a.index range
  refine ⟨after, store, kept, updated, ⟨a.ids, kept, updated, ?_⟩, ?_⟩
  · simp only [Input.address, written, Int.toNat_natCast]
    exact bound
  · have ptr : ExactValue ge e le m (pointer r) _ := temp_exact _ bound
    refine assign_step (Static.deref_exact (scalarExprType d) ptr)
      (layout_exact ge.genv_cenv d).2.2.2.1 arg cast ?_
    rw [world.unsigned a.ref (Nat.le_of_lt a.index.isLt)]
    exact store

end LeanC.Native.Heap

namespace LeanC.Native.Resource
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native.Aggregate
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- Assign a checked integer expression through a pointer. The destination
type determines the conversion. The postcondition discharges the next
certified read for the same pointer, even on first initialization. -/
def certifyHeapStoreIn {scope : List Type} {src dst : IntegerDecl}
    {I : Type u} {bindings : I → IntegerBindings} {value : I → Int}
    (ctx : ScopedDraft scope) (extras : Rules ctx.rs) [Supports storeHistory extras ctx.store]
    (r : CVarRef (ScopedDraft scope) (CPointerType (ScalarDecl.integer dst).type))
    (rhs : CheckedInteger (ScopedDraft scope) bindings src value)
    (resources : CExpr.ResourceProof ctx (.deref (.var r)) (storeRhs rhs.term.expr)) :
    Certified ctx extras (.deref (.var r)) (write := storeRhs rhs.term.expr)
      (fun source code => ∃ place arg, Heap.Correct r source place ∧
        IntegerCorrect src rhs.term.expr bindings value arg ∧ code = .Sassign place arg)
      (fun i : I × Heap.Destination (.integer dst) => Heap.offset (.integer dst) i.2.count.toNat)
      (fun i _ _ _ le m => IntegerMatches (bindings i.1) le ∧ i.2.ready r le m)
      (fun i le m tr le' after =>
        let a := i.2
        let z := convertInt dst.kind (value i.1)
        tr = E0 ∧ le' = le ∧ Heap.Store a.ids m a.ref a.index z after ∧
        Heap.Realizes a.heap a.ids after ∧
        Heap.Agrees a.heap (Heap.write a.contents a.ref a.index z) a.ids after ∧
        Heap.Matches r (a.written z (convert_range _ _)) le' after) := by
  have arg := integer_lowering rhs
  refine ⟨resources.transfer rfl, (Heap.Pointer.var r).storeCode (lowerInteger rhs.term.tree), oneStepCosts,
    ⟨_, _, Heap.correct r, arg, rfl⟩, ?_⟩
  rintro ⟨i,a⟩ xi ge fn k e le m ⟨env,ready⟩
  obtain ⟨range, _, run⟩ := arg.evaluate i
  have cast := int_cast src.kind dst.kind range m
  rw [← arg.type_correct] at cast
  obtain ⟨after, store, world, agree, matched, step⟩ :=
    Heap.Destination.assign ready (z := convertInt dst.kind (value i)) (convert_range _ _)
      (run env ge e m) cast
  exact Executes.store (ctx := ctx) (extras := extras) store (step xi fn k)
    ⟨rfl,rfl,store,world,agree,matched⟩ _

end LeanC.Native.Resource
