import LeanC.Native.HeapTransitions
import LeanC.Native.StaticIndex
import LeanC.Native.FieldEvaluation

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

def stride (d : ScalarDecl) := (scalarObjectBytes d.kind).toNat

theorem stride_pos (d : ScalarDecl) : 0 < stride d := by
  have h := (scalar_layout (PTree.empty _) d).2.2.1
  unfold stride
  omega

def scalarLayout (d : ScalarDecl) : CObjectLayout :=
  ⟨stride d, stride d, stride_pos d, stride_pos d, Nat.dvd_refl _⟩

def scalarTarget : CAllocationTarget ScalarDecl :=
  ⟨fun d => some (scalarLayout d), 18446744073709551615⟩

theorem layout_exact (ce : composite_env) (d : ScalarDecl) :
    intOfZ (sizeof ce (scalarExprType d)) = (stride d : Int) ∧
    intOfZ (alignof ce (scalarExprType d)) = (stride d : Int) ∧
    intOfZ (size_chunk (scalarChunk d.kind)) = (stride d : Int) ∧
    access_mode (scalarExprType d) = .By_value (scalarChunk d.kind) ∧
    type_is_volatile (scalarExprType d) = false := by
  obtain ⟨size, align, pos, _⟩ := scalar_layout ce d
  have access := scalar_access ce d.kind
  rw [scalar_unqualified] at access
  rw [stride, Int.toNat_of_nonneg (by omega), ← access.2.1]
  exact ⟨size, align, size, access.1, access.2.2.2⟩

variable {h : CHeap scalarTarget} {ids : Blocks} {m next : mem} {d : ScalarDecl} {n z : Int}
    {ref : CDynamicMemoryBlock h ⟨d,n⟩} {i : Fin n.toNat}

def offset (d : ScalarDecl) (j : Nat) := j * stride d

theorem element_range (ref : CDynamicMemoryBlock h ⟨d,n⟩) (i : Fin n.toNat) :
    offset d i.val + stride d ≤ offset d n.toNat ∧ stride d ∣ offset d i.val := by
  obtain ⟨p⟩ := h.valid _ _ ref.live
  have known : scalarLayout d = p.layout := Option.some.inj p.layoutOf
  have bounds := p.element_range i
  unfold CPreparedAllocation.bytes at bounds
  rw [← known, Nat.add_mul, Nat.one_mul] at bounds
  exact bounds

theorem Realizes.unsigned (world : Realizes h ids m) (ref : CDynamicMemoryBlock h ⟨d,n⟩)
    {j : Nat} (inside : j ≤ n.toNat) :
    Ptrofs.unsigned (sizeWord (offset d j)) = zOfInt (offset d j) :=
  size_exact (Nat.le_trans (Nat.mul_le_mul_right _ inside) (world.live _ _ ref.live).fits)

theorem Realizes.access (world : Realizes h ids m) (ref : CDynamicMemoryBlock h ⟨d,n⟩)
    (i : Fin n.toNat) (p : permission) :
    Mem.valid_access m (scalarChunk d.kind) (ids ref.id) (zOfInt (offset d i.val)) p := by
  obtain ⟨bound, aligned⟩ := element_range ref i
  have size := (layout_exact (PTree.empty _) d).2.2.1
  constructor
  · intro byte inside
    apply ((world.live _ _ ref.live).permission _ _ _).mpr
    change -8 ≤ intOfZ byte ∧ intOfZ byte < (offset d n.toNat : Int)
    change intOfZ (zOfInt (offset d i.val)) ≤ intOfZ byte ∧ intOfZ byte <
      intOfZ (ZArith.BinInt.Z.add (zOfInt (offset d i.val)) (size_chunk (scalarChunk d.kind))) at inside
    rw [Layout.plus, intOfZ_zOfInt, size] at inside
    omega
  · have chunk := Layout.divides (CompCert4Lean.Common.Memdata.align_size_chunk_divides (scalarChunk d.kind))
    rw [size] at chunk
    obtain ⟨k, eq⟩ := Int.dvd_trans chunk (Int.ofNat_dvd.mpr aligned)
    refine ⟨zOfInt k, ?_⟩
    change zOfInt (offset d i.val) = zOfInt (intOfZ (align_chunk (scalarChunk d.kind)) * intOfZ (zOfInt k))
    rw [intOfZ_zOfInt, eq]

/-- Match a source value (or floating-point bit pattern) to a specific
live generation, index and memory. A grant alone cannot establish this. -/
structure Initialized (ids : Blocks) (m : mem) (ref : CDynamicMemoryBlock h ⟨d,n⟩)
    (i : Fin n.toNat) (z : Int) : Prop where
  range : scalarRange d.kind z
  load : Mem.load (scalarChunk d.kind) m (ids ref.id) (zOfInt (offset d i.val)) =
    some (scalarDatum d.kind z)

def Store (ids : Blocks) (m : mem) (ref : CDynamicMemoryBlock h ⟨d,n⟩)
    (i : Fin n.toNat) (z : Int) (next : mem) :=
  Mem.store (scalarChunk d.kind) m (ids ref.id) (zOfInt (offset d i.val))
    (scalarDatum d.kind z) = some next

theorem Realizes.initialize (world : Realizes h ids m) (ref : CDynamicMemoryBlock h ⟨d,n⟩)
    (i : Fin n.toNat) (range : scalarRange d.kind z) :
    ∃ next, Store ids m ref i z next ∧ Realizes h ids next ∧ Initialized ids next ref i z := by
  obtain ⟨next, stored⟩ := Mem.valid_access_store _ _ _ _ (scalarDatum d.kind z)
    (world.access ref i .Writable)
  refine ⟨next, stored, world.store (by rw [intOfZ_zOfInt]; omega) stored, range, ?_⟩
  rw [Mem.load_store_same _ _ _ _ _ _ stored]
  exact congrArg some (carrier_roundtrip (r := .plainRead d.kind) (bf := .Full) (raw := z) rfl range)


theorem Initialized.unique {y : Int} (a : Initialized ids m ref i z)
    (b : Initialized ids m ref i y) : z = y := by
  have eq := Option.some.inj (a.load.symm.trans b.load)
  apply Option.some.inj
  rw [← read_back a.range, eq, read_back b.range]

theorem fresh_uninitialized
    (fresh : ∀ chunk off v, 0 ≤ intOfZ off → Mem.load chunk m (ids ref.id) off = some v → v = .Vundef) :
    ¬Initialized ids m ref i z := by
  intro init
  have eq := fresh _ _ _ (by rw [intOfZ_zOfInt]; omega) init.load
  generalize d.kind = k at eq
  cases k with
  | scalarFloat f => cases f <;> cases eq
  | scalarInt k => cases k <;> cases eq

private theorem separate (d : ScalarDecl) {i j : Nat} (lt : i < j) :
    intOfZ (ZArith.BinInt.Z.add (zOfInt (offset d i)) (size_chunk (scalarChunk d.kind))) ≤
    intOfZ (zOfInt (offset d j)) := by
  rw [Layout.plus, intOfZ_zOfInt, intOfZ_zOfInt, (layout_exact (PTree.empty _) d).2.2.1]
  have h := Nat.mul_le_mul_right (stride d) (show i + 1 ≤ j from lt)
  rw [Nat.add_mul, Nat.one_mul] at h
  unfold offset
  omega

theorem Initialized.other_index {j : Fin n.toNat} {y : Int} (init : Initialized ids m ref i z)
    (write : Store ids m ref j y next) (ne : i ≠ j) : Initialized ids next ref i z := by
  refine ⟨init.range, ?_⟩
  unfold Store at write
  have apart := Nat.lt_or_gt_of_ne (show i.val ≠ j.val from fun eq => ne (Fin.ext eq))
  erw [Mem.load_store_other _ _ _ _ _ _ write _ _ _ (.inr (apart.imp (separate d) (separate d)))]
  exact init.load

theorem Initialized.other_block {d' : ScalarDecl} {n' y : Int}
    {other : CDynamicMemoryBlock h ⟨d',n'⟩} {j : Fin n'.toNat}
    (init : Initialized ids m ref i z) (world : Realizes h ids m)
    (write : Store ids m other j y next) (ne : ref.id ≠ other.id) :
    Initialized ids next ref i z := by
  have diff : ids ref.id ≠ ids other.id := fun eq =>
    ne (world.distinct _ _ ref.id_lt_next other.id_lt_next eq)
  refine ⟨init.range, ?_⟩
  unfold Store at write
  erw [Mem.load_store_other _ _ _ _ _ _ write _ _ _ (.inl diff)]
  exact init.load

end LeanC.Native.Heap
