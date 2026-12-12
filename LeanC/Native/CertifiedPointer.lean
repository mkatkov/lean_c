import LeanC.Native.HeapContents
import LeanC.Native.CertifiedExpression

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

/-- A source pointer in the named input slot denotes an element of an
existing live generation. The count, index and contents can all vary. -/
structure Input (d : ScalarDecl) where
  heap : CHeap scalarTarget
  count : Int
  ref : CDynamicMemoryBlock heap ⟨d,count⟩
  contents : Contents
  index : Int
  value : Int
  read : read? contents ref index = some value
  range : scalarRange d.kind value

variable {Γ : Type u} [CContext Γ] {d : ScalarDecl}

def pointer (r : CVarRef Γ (CPointerType d.type)) : expr :=
  .Etempvar (tempId r.toNat) (.Tpointer (scalarExprType d) noattr)

def deref (r : CVarRef Γ (CPointerType d.type)) : expr := .Ederef (pointer r) (scalarExprType d)

def Input.address (a : Input d) (ids : Blocks) :=
  val.Vptr (ids a.ref.id) (sizeWord (offset d a.index.toNat))

def Matches (r : CVarRef Γ (CPointerType d.type)) (a : Input d) (le : temp_env) (m : mem) : Prop :=
  ∃ ids, Realizes a.heap ids m ∧ Agrees a.heap a.contents ids m ∧
    PTree.get (tempId r.toNat) le = some (a.address ids)

theorem input_exact {r : CVarRef Γ (CPointerType d.type)} {a : Input d} {le : temp_env} {m : mem}
    (ready : Matches r a le m) (ge : genv) (e : env) :
    ExactValue ge e le m (deref r) (scalarDatum d.kind a.value) := by
  obtain ⟨ids, world, agree, bound⟩ := ready
  obtain ⟨i, eq, known⟩ := read_some.mp a.read
  unfold Input.address at bound
  rw [eq, Int.toNat_natCast] at bound
  exact world.read (agree _ _ known) (temp_exact _ bound)

structure Correct (r : CVarRef Γ (CPointerType d.type)) (source : CExpr Γ d.type) (code : expr) : Prop where
  original : source = .deref (.var r) ∧ code = .Ederef (pointer r) (scalarExprType d)
  types : typeof (pointer r) = .Tpointer (scalarExprType d) noattr ∧
    typeof code = scalarExprType d ∧ type_is_volatile (typeof code) = false
  evaluate : ∀ (a : Input d) {le m}, Matches r a le m → ∀ ge e,
    (read? a.contents a.ref a.index = some a.value) ∧ scalarRange d.kind a.value ∧
    ExactValue ge e le m code (scalarDatum d.kind a.value) ∧
    readBack d.kind (scalarDatum d.kind a.value) = some a.value

theorem correct (r : CVarRef Γ (CPointerType d.type)) :
    Correct r (.deref (.var r)) (deref r) :=
  ⟨⟨rfl,rfl⟩, ⟨rfl,rfl,(layout_exact (PTree.empty _) d).2.2.2.2⟩,
    fun a _ _ ready ge e => ⟨a.read, a.range, input_exact ready ge e, read_back a.range⟩⟩

end LeanC.Native.Heap

namespace LeanC.Native.Resource
open LeanC.Clight LeanC.Native.Aggregate
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- The slot, destination and lowering are fixed across all valid inputs.
The heap exists at entry. This statement allocates no additional bytes. -/
def certifyHeapReadIn {scope : List Type} {d : ScalarDecl}
    (ctx : ScopedDraft scope) (extras : Rules ctx.rs) [SupportsPure extras ctx.store]
    (r : CVarRef (ScopedDraft scope) (CPointerType d.type)) (resources : CExpr.ResourceProof ctx (.deref (.var r)))
    (dst : ident)
    (fresh : tempId r.toNat ≠ dst) :
    Certified ctx extras (.deref (.var r))
      (fun src code => ∃ a, Heap.Correct r src a ∧ code = .Sset dst a)
      (fun a : Heap.Input d => Heap.offset d a.count.toNat)
      (fun a _ _ _ le m => Heap.Matches r a le m)
      (fun a le m tr le' m' => tr = E0 ∧ m' = m ∧ Heap.Matches r a le' m' ∧
        le' = PTree.set dst (scalarDatum d.kind a.value) le ∧
        (PTree.get dst le').bind (readBack d.kind) = some a.value) := by
  have cert := Heap.correct r
  refine ⟨resources.transfer rfl, .Sset dst (Heap.deref r), pureCosts, ⟨_,cert,rfl⟩, ?_⟩
  intro a xi ge fn k e le m ready
  obtain ⟨_, _, read, observed⟩ := cert.evaluate a ready ge e
  apply Total.weaken (include_context (ctx := ctx) (extras := extras)
    (value_resources read (Heap.offset d a.count.toNat) xi fn dst k))
  intro xs last h
  refine ⟨⟨_, _, h.1.result, h.1.silent, rfl, ?_, rfl, ?_⟩, h.2⟩
  · obtain ⟨ids, world, agree, found⟩ := ready
    exact ⟨ids, world, agree, (PTree.gso _ le fresh).trans found⟩
  · erw [PTree.gss, Option.bind_some]
    exact observed

end LeanC.Native.Resource
