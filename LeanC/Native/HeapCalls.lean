import LeanC.Native.HeapBudget
import LeanC.Native.HeapAssignment
import LeanC.Native.ExternalCall

namespace LeanC.Native.Heap
open LeanC.Native.Resource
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
open CompCert4Lean.Common.AST (cc_default external_function)
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.Events (E0 external_call)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Events (extcall_malloc_sem extcall_free_sem extcall_free_ok)

variable {ge : genv} {e : env} {le : temp_env} {m after : mem}
    {h h' : CHeap scalarTarget} {ids : Blocks} {d : ScalarDecl} {count : Int}
    {reply : CAllocatorReply} {contents : Contents}

def voidPtr := Ctypes.type.Tpointer .Tvoid noattr

def allocationSize (d : ScalarDecl) (a : expr) : expr :=
  .Ebinop .Omul (.Ecast a (intType .u64)) (integerLiteral .u64 (stride d)) (intType .u64)

def mallocCode (dst id : ident) (d : ScalarDecl) (a : expr) :=
  callCode (some dst) id [intType .u64] voidPtr [allocationSize d a]

def freeCode (id : ident) (a : expr) :=
  callCode none id [voidPtr] .Tvoid [a]

def allocationCost : CellCost := ⟨fun bytes => bytes + 8⟩

theorem allocation_value {a : expr} {src : IntKind}
    (prepared : CPreparedAllocation scalarTarget ⟨d,count⟩)
    (ty : typeof a = intType src) (range : InRange src count)
    (arg : ExactValue ge e le m a (intValue src count)) :
    InRange .u64 (offset d count.toNat) ∧
    ExactValue ge e le m (allocationSize d a) (intValue .u64 (offset d count.toNat)) := by
  have positive : 0 < count := prepared.positive
  have fits : offset d count.toNat ≤ 18446744073709551615 :=
    Nat.le_trans (Nat.le_of_eq (payload_eq prepared)) prepared.fits
  have lower : count.toNat ≤ offset d count.toNat :=
    Nat.le_mul_of_pos_right _ (stride_pos d)
  have strideFits : stride d ≤ offset d count.toNat :=
    Nat.le_mul_of_pos_left _ (by omega)
  have inCount : InRange .u64 count := by change 0 ≤ count ∧ count < 18446744073709551616; omega
  have inStride : InRange .u64 (stride d) := by
    change 0 ≤ (stride d : Int) ∧ (stride d : Int) < 18446744073709551616
    omega
  have inSize : InRange .u64 (offset d count.toNat) := by
    change 0 ≤ (offset d count.toNat : Int) ∧ (offset d count.toNat : Int) < 18446744073709551616
    omega
  have cast := int_cast src .u64 range m
  rw [← ty, convert_preserves inCount] at cast
  have product : ringAt .productOp .u64 count (stride d) = some (offset d count.toNat : Int) := by
    rw [ringAt, convert_preserves inCount, convert_preserves inStride]
    change some (convertInt .u64 (count * (stride d : Int))) = _
    have eq : (offset d count.toNat : Int) = count * (stride d : Int) := by
      rw [offset, Int.natCast_mul, Int.toNat_of_nonneg (by omega)]
    rw [← eq, convert_preserves inSize]
  have mul := ring_correct ge.genv_cenv m .productOp rfl inCount inStride product
  have size : ExactValue ge e le m (allocationSize d a) (intValue .u64 (offset d count.toNat)) :=
    binary_exact (intType .u64) (cast_exact (intType .u64) arg cast)
      (integerLiteral_exact .u64 (stride d)) mul
  exact ⟨inSize,size⟩

theorem allocation_args {a : expr} {src : IntKind}
    (prepared : CPreparedAllocation scalarTarget ⟨d,count⟩)
    (ty : typeof a = intType src) (range : InRange src count)
    (arg : ExactValue ge e le m a (intValue src count)) :
    ExactArgs ge e le m [allocationSize d a] [intType .u64]
      [Vptrofs (sizeWord (offset d count.toNat))] := by
  obtain ⟨_,size⟩ := allocation_value prepared ty range arg
  have fits : offset d count.toNat ≤ 18446744073709551615 :=
    Nat.le_trans (Nat.le_of_eq (payload_eq prepared)) prepared.fits
  refine ExactArgs.cons size ?_ .nil
  change some (val.Vlong (longWord (offset d count.toNat))) =
    some (.Vlong (Int64.repr (Ptrofs.unsigned (sizeWord (offset d count.toNat)))))
  rw [size_exact fits]
  rfl

def forget (contents : Contents) (g : Nat) : Contents :=
  fun i j => if i = g then none else contents i j

theorem Agrees.allocate {ref : CDynamicMemoryBlock h' ⟨d,count⟩}
    (agree : Agrees h contents ids m) (world : Realizes h ids m)
    (outcome : CAllocationResult (.fresh (heap := h)) ⟨d,count⟩ reply h')
    (grant : outcome.block? = some ref) (same : Mem.unchanged_on (Other m.nextblock) m after) :
    Agrees h' (forget contents h.nextId) (install ids h.nextId m.nextblock) after := by
  intro d' n r i z known
  unfold forget at known
  split at known
  · contradiction
  · rename_i ne
    have live := r.live
    rw [outcome.lookup_after grant, ite_eq_right ne] at live
    let prev : CDynamicMemoryBlock h ⟨d',n⟩ := ⟨r.id,live⟩
    have init := agree prev i known
    refine ⟨init.range, ?_⟩
    unfold install
    erw [ite_eq_right ne]
    exact Mem.load_unchanged_on _ _ _ _ _ _ _ same (fun _ _ => world.fresh _ prev.id_lt_next) init.load

variable {scope : List Type} {ctx : ScopedDraft scope} {extras : Rules ctx.rs}
    {id dst : ident} {xi : ExternalCalls} {fn : function} {k : cont}

def allocated (h : CHeap scalarTarget) (ids : Blocks) (contents : Contents) (m : mem)
    (ref : CDynamicMemoryBlock h' ⟨d,count⟩) (dst : ident) (le : temp_env) : Post :=
  fun tr le' after =>
    let mapped := install ids h.nextId m.nextblock
    tr = E0 ∧ le' = PTree.set dst (.Vptr (mapped ref.id) Ptrofs.zero) le ∧
    Realizes h' mapped after ∧ Agrees h' (forget contents h.nextId) mapped after ∧
    Mem.unchanged_on (Other m.nextblock) m after ∧
    (∀ a, live after a → a.1 ≠ mapped ref.id → live m a) ∧
    ∀ i z, ¬Initialized mapped after ref i z

theorem allocate_statement [Supports (callHistory .EF_malloc) extras ctx.store]
    {ref : CDynamicMemoryBlock h' ⟨d,count⟩} {a : expr} {src : IntKind}
    (world : Realizes h ids m) (agree : Agrees h contents ids m)
    (outcome : CAllocationResult (.fresh (heap := h)) ⟨d,count⟩ reply h')
    (grant : outcome.block? = some ref)
    (linked : Linked ge e id .EF_malloc [intType .u64] voidPtr)
    (ty : typeof a = intType src) (range : InRange src count)
    (arg : ExactValue ge e le m a (intValue src count)) :
    Executes (required extras) (withExtras (callCosts allocationCost) ctx.store)
      (offset d count.toNat) xi ge fn k e le m (mallocCode dst id d a)
      (allocated h ids contents m ref dst le) := by
  obtain ⟨prepared, _⟩ := outcome.granted grant
  have args := allocation_args prepared ty range arg
  obtain ⟨next, call, kept, same, uninit⟩ :=
    world.allocate (Nat.le_refl _) outcome grant (Genv.to_senv ge.genv_genv)
  have region := kept.live _ _ ref.live
  have space := (malloc_space ((call _ _ _).mpr ⟨rfl,rfl,rfl⟩) region).mpr (Nat.le_refl _)
  exact Executes.externalCall (ctx := ctx) (extras := extras) linked args call space
    ⟨rfl,rfl,kept,agree.allocate world outcome grant same,same,
      fun _ => malloc_other ((call _ _ _).mpr ⟨rfl,rfl,rfl⟩), fun _ _ => fresh_uninitialized uninit⟩


def released (ids : Blocks) (contents : Contents) (m : mem)
    (ref : CDynamicMemoryBlock h ⟨d,count⟩) (le : temp_env) : Post :=
  fun tr le' after => tr = E0 ∧ le' = le ∧ Realizes (h.free ref) ids after ∧
    Agrees (h.free ref) contents ids after ∧ Dead after (ids ref.id) ∧
    Extra m after 0 ∧ Mem.unchanged_on (Other (ids ref.id)) m after

theorem free_statement [Supports (callHistory .EF_free) extras ctx.store]
    (ref : CDynamicMemoryBlock h ⟨d,count⟩) {a : expr}
    (world : Realizes h ids m) (agree : Agrees h contents ids m)
    (linked : Linked ge e id .EF_free [voidPtr] .Tvoid)
    (ty : typeof a = .Tpointer (scalarExprType d) noattr)
    (arg : ExactValue ge e le m a (.Vptr (ids ref.id) Ptrofs.zero)) :
    Executes (required extras) (withExtras (callCosts CResource.zero) ctx.store)
      (offset d count.toNat) xi ge fn k e le m (freeCode id a)
      (released ids contents m ref le) := by
  obtain ⟨next, run, kept, dead, same⟩ := world.release ref (Genv.to_senv ge.genv_genv)
  have args : ExactArgs ge e le m [a] [voidPtr] [.Vptr (ids ref.id) Ptrofs.zero] :=
    .cons arg (by rw [ty]; rfl) .nil
  exact Executes.externalCall (ctx := ctx) (extras := extras) linked args
    (silent_call extcall_free_ok run) (free_space run)
    ⟨rfl,rfl,kept,agree.release world same,dead,free_space run,same⟩

/-- When a computation only acquires permissions in one new block,
retiring that block erases its entire contribution to retained space. -/
theorem no_retained {m acquired changed after : mem} {b : block}
    (other : ∀ a, live acquired a → a.1 ≠ b → live m a)
    (between : Extra acquired changed 0) (released : Extra changed after 0) (gone : Dead after b) :
    Extra m after 0 := by
  have zero : Extra acquired after 0 := between.trans released
  intro xs unique all
  apply zero xs unique
  intro a ha
  obtain ⟨here, absent⟩ := all a ha
  exact ⟨here, fun h => absent (other a h (fun eq => gone a.2 .Cur .Nonempty (by rw [← eq]; exact here)))⟩

end LeanC.Native.Heap
