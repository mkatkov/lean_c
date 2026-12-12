import LeanC.Native.PointerValidity
import LeanC.Native.HeapAssignment

namespace LeanC.Native.Heap
open LeanC.Native.Aggregate LeanC.Native.Resource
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
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)

namespace Pointer
variable {Γ : Type u} [CContext Γ] {d : ScalarDecl} {a : CExpr Γ (CPointerType d.type)}
    {path : Pointer d a} {bindings : IntegerBindings} {ids : Blocks}
    {h : CHeap scalarTarget} {count : Int} {ref : CDynamicMemoryBlock h ⟨d,count⟩}
    {start pos tests : Nat} {ge : genv} {e : env} {le : temp_env} {m : mem}
    {dst : ident}

/-- Only the root pointer and the integer input slots are given. The
target must compute every other address from the original operands. -/
structure Ready (path : Pointer d a) (bindings : IntegerBindings) (ids : Blocks)
    (ref : CDynamicMemoryBlock h ⟨d,count⟩) (start : Nat) (le : temp_env) (m : mem) : Prop where
  world : Realizes h ids m
  ints : IntegerMatches bindings le
  base : PTree.get (tempId path.root.toNat) le = some (ptrValue d (ids ref.id) start)

def Fresh (path : Pointer d a) (dst : ident) (bindings : IntegerBindings) :=
  tempId path.root.toNat ≠ dst ∧ Control.FreshFor dst bindings

theorem Ready.keep (ready : Ready path bindings ids ref start le m)
    (fresh : path.Fresh dst bindings) (out : val) :
    Ready path bindings ids ref start (PTree.set dst out le) m where
  world := ready.world
  ints i kind x found := (PTree.gso out le (fresh.2 i kind x found)).trans (ready.ints i kind x found)
  base := (PTree.gso out le fresh.1).trans ready.base

/-- Exact address, unsigned byte offset and permission boundary. The
one-past case is a legal computed value, with neither a load nor a store. -/
structure Address (ids : Blocks) (ref : CDynamicMemoryBlock h ⟨d,count⟩)
    (pos : Nat) (m : mem) : Prop where
  bound : pos ≤ count.toNat
  unsigned : Ptrofs.unsigned (sizeWord (offset d pos)) = zOfInt (offset d pos)
  weak : Mem.weak_valid_pointer m (ids ref.id) (zOfInt (offset d pos)) = true
  valid : Mem.valid_pointer m (ids ref.id) (zOfInt (offset d pos)) = true ↔ pos < count.toNat
  endLoad : pos = count.toNat → ∀ ge e le p,
    ExactValue ge e le m p (ptrValue d (ids ref.id) pos) → ∀ v,
      ¬eval_expr ge e le m (.Ederef p (scalarExprType d)) v
  endStore : pos = count.toNat → ∀ chunk v after,
    Mem.storev chunk m (ptrValue d (ids ref.id) pos) v ≠ some after

theorem Address.ofBound (world : Realizes h ids m) (bound : pos ≤ count.toNat) : Address ids ref pos m := by
  have unsigned := world.unsigned ref bound
  refine ⟨bound, unsigned, ?_, ?_, ?_, ?_⟩
  · rw [← unsigned]
    exact world.weak_valid ref bound
  · rw [← unsigned]
    exact world.valid_address ref bound
  · rintro rfl _ _ _ _ ptr
    exact world.one_past_unreadable ref ptr
  · rintro rfl
    exact world.one_past_unwritable ref

theorem address (ev : EvalIn bindings count.toNat start path pos tests)
    (ready : Ready path bindings ids ref start le m) : Address ids ref pos m :=
  .ofBound ready.world ev.bounds.2.1

def loadCode (d : ScalarDecl) (p : expr) := expr.Ederef p (scalarExprType d)

def readCode (path : Pointer d a) (dst : ident) : statement :=
  path.emit (fun p => .Sset dst (loadCode d p))

def addressCode (path : Pointer d a) (dst : ident) : statement := path.emit (.Sset dst)

def storeCode (path : Pointer d a) (rhs : expr) : statement :=
  path.emit (fun p => .Sassign (loadCode d p) rhs)

theorem form (ev : EvalIn bindings count.toNat start path pos tests)
    (ready : Ready path bindings ids ref start le m) (dst : ident) (xi : ExternalCalls)
    (ge : genv) (fn : function) (k : cont) (e : env) :
    Address ids ref pos m ∧
    Silent xi ge (tests+1) (.State fn (path.addressCode dst) k e le m)
      (.State fn .Sskip k e (PTree.set dst (ptrValue d (ids ref.id) pos) le) m) := by
  obtain ⟨p, _, exactPtr, steps⟩ := selected ev ready.ints ready.base (.Sset dst) xi ge fn k e m
  exact ⟨address ev ready, Control.join steps (.next (exactPtr.step_set xi fn dst k) rfl (.done _))⟩

theorem read {input : Input d}
    (ev : EvalIn bindings input.count.toNat start path input.index.toNat tests)
    (ready : Ready path bindings ids input.ref start le m)
    (agree : Agrees input.heap input.contents ids m) (dst : ident)
    (xi : ExternalCalls) (ge : genv) (fn : function) (k : cont) (e : env) :
    Address ids input.ref input.index.toNat m ∧ input.index.toNat < input.count.toNat ∧
    Silent xi ge (tests+1) (.State fn (path.readCode dst) k e le m)
      (.State fn .Sskip k e (PTree.set dst (scalarDatum d.kind input.value) le) m) := by
  obtain ⟨p, _, ptr, steps⟩ := selected ev ready.ints ready.base
    (fun p => .Sset dst (loadCode d p)) xi ge fn k e m
  obtain ⟨i, eq, known⟩ := read_some.mp input.read
  rw [eq, Int.toNat_natCast] at ptr
  have value := ready.world.read (agree _ _ known) ptr
  exact ⟨address ev ready, by rw [eq, Int.toNat_natCast]; exact i.isLt,
    Control.join steps (.next (value.step_set xi fn dst k) rfl (.done _))⟩

/-- A store discharges the same source and target initialization
obligations as a direct write. The selected address may depend on
arithmetic and tests. No load of the preceding value is required. -/
theorem assign {dest : Destination d} {rhs : expr} {y : val} {z : Int}
    (ev : EvalIn bindings dest.count.toNat start path dest.index.val tests)
    (ready : Ready path bindings dest.ids dest.ref start le m)
    (agree : Agrees dest.heap dest.contents dest.ids m)
    (range : scalarRange d.kind z) (arg : ExactValue ge e le m rhs y)
    (cast : Cop.sem_cast y (typeof rhs) (scalarExprType d) m = some (scalarDatum d.kind z))
    (xi : ExternalCalls) (fn : function) (k : cont) :
    ∃ after p, Store dest.ids m dest.ref dest.index z after ∧
      Ready path bindings dest.ids dest.ref start le after ∧
      Agrees dest.heap (write dest.contents dest.ref dest.index z) dest.ids after ∧
      typeof p = ptrType d ∧
      ExactLocation ge e le m (loadCode d p) (dest.ids dest.ref.id)
        (sizeWord (offset d dest.index.val)) .Full ∧
      Silent xi ge tests (.State fn (path.storeCode rhs) k e le m)
        (.State fn (.Sassign (loadCode d p) rhs) k e le m) ∧
      ∀ tr next, step1 xi ge (.State fn (.Sassign (loadCode d p) rhs) k e le m) tr next ↔
        tr = E0 ∧ next = .State fn .Sskip k e le after := by
  obtain ⟨p, ty, ptr, steps⟩ := selected ev ready.ints ready.base
    (fun p => .Sassign (loadCode d p) rhs) xi ge fn k e m
  obtain ⟨after, stored, world, updated⟩ := agree.initialize ready.world dest.ref dest.index range
  have loc := Static.deref_exact (scalarExprType d) ptr
  refine ⟨after, p, stored, ⟨world, ready.ints, ready.base⟩, updated, ty, loc, steps,
    assign_step loc (layout_exact ge.genv_cenv d).2.2.2.1 arg cast ?_ xi fn k⟩
  rw [ready.world.unsigned dest.ref (Nat.le_of_lt dest.index.isLt)]
  exact stored

end Pointer
end LeanC.Native.Heap
