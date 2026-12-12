import LeanC.Native.PointerRead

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

/-- Partial source contents indexed by allocation generation and element.
An absent entry makes no claim about the corresponding bytes. -/
abbrev Contents := Nat → Nat → Option Int

variable {h : CHeap scalarTarget} {ids : Blocks} {m next : mem} {d : ScalarDecl} {n z x : Int}
    {ref : CDynamicMemoryBlock h ⟨d,n⟩} {i : Fin n.toNat} {contents : Contents}

def read? (contents : Contents) (ref : CDynamicMemoryBlock h ⟨d,n⟩) (x : Int) :=
  (ref.atIndex? x).bind fun j => contents ref.id j.val

theorem read_some : read? contents ref x = some z ↔
    ∃ j : Fin n.toNat, x = (j.val : Int) ∧ contents ref.id j.val = some z := by
  rw [read?, CDynamicMemoryBlock.atIndex?, Option.bind_eq_some_iff]
  simp only [boundedIndex?_some]

def write (contents : Contents) (ref : CDynamicMemoryBlock h ⟨d,n⟩) (i : Fin n.toNat) (z : Int) :
    Contents := fun g j => if g = ref.id ∧ j = i.val then some z else contents g j

theorem read_write (contents : Contents) (ref : CDynamicMemoryBlock h ⟨d,n⟩)
    (i : Fin n.toNat) (z : Int) : read? (write contents ref i z) ref i.val = some z :=
  read_some.mpr ⟨i, rfl, ite_eq_left ⟨rfl,rfl⟩⟩

/-- Every known element in a live block has a representable value in the
source and exactly the corresponding bytes in the target memory. -/
def Agrees (h : CHeap scalarTarget) (contents : Contents) (ids : Blocks) (m : mem) :=
  ∀ {d : ScalarDecl} {n : Int} (ref : CDynamicMemoryBlock h ⟨d,n⟩) (i : Fin n.toNat) {z},
    contents ref.id i.val = some z → Initialized ids m ref i z

theorem Agrees.empty : Agrees h (fun _ _ => none) ids m :=
  by intro _ _ _ _ _ he; contradiction

theorem Agrees.write (agree : Agrees h contents ids m) (world : Realizes h ids m)
    (stored : Store ids m ref i z next) (init : Initialized ids next ref i z) :
    Agrees h (Heap.write contents ref i z) ids next := by
  intro d' n' other j y known
  unfold Heap.write at known
  by_cases same : other.id = ref.id
  · have equal := other.live
    rw [same, ref.live] at equal
    cases Option.some.inj equal
    have he : other = ref := by cases other; cases ref; cases same; rfl
    subst other
    by_cases atIndex : j = i
    · subst j
      rw [ite_eq_left ⟨rfl,rfl⟩] at known
      cases known
      exact init
    · rw [ite_eq_right (fun a => atIndex (Fin.ext a.2))] at known
      exact (agree _ _ known).other_index stored atIndex
  · rw [ite_eq_right (fun a => same a.1)] at known
    exact (agree _ _ known).other_block world stored same

theorem Agrees.initialize (agree : Agrees h contents ids m) (world : Realizes h ids m)
    (ref : CDynamicMemoryBlock h ⟨d,n⟩) (i : Fin n.toNat) (range : scalarRange d.kind z) :
    ∃ next, Store ids m ref i z next ∧ Realizes h ids next ∧
      Agrees h (Heap.write contents ref i z) ids next := by
  obtain ⟨next, stored, kept, init⟩ := world.initialize ref i range
  exact ⟨next, stored, kept, agree.write world stored init⟩

theorem Agrees.release (agree : Agrees h contents ids m) (world : Realizes h ids m)
    (same : Mem.unchanged_on (Other (ids ref.id)) m next) :
    Agrees (h.free ref) contents ids next := by
  intro d' n' other j y known
  have live := other.live
  have ne : other.id ≠ ref.id := by
    intro eq
    rw [eq, CHeap.free_dead] at live
    contradiction
  rw [CHeap.free_other _ _ ne] at live
  let prev : CDynamicMemoryBlock h ⟨d', n'⟩ := ⟨other.id, live⟩
  have apart : ids prev.id ≠ ids ref.id := fun eq =>
    ne (world.distinct _ _ prev.id_lt_next ref.id_lt_next eq)
  have init := agree prev j known
  exact ⟨init.range, Mem.load_unchanged_on _ _ _ _ _ _ _ same (fun _ _ => apart) init.load⟩

end LeanC.Native.Heap
