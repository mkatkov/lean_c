import LeanC.Native.ComputedPointer

namespace LeanC.Native.Resource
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
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)

variable {scope : List Type} {d : ScalarDecl} {a : CExpr (ScopedDraft scope) (CPointerType d.type)}
    {I : Type u} {bindings : I → IntegerBindings} {start pos tests : I → Nat}
    {ctx : ScopedDraft scope} {extras : Rules ctx.rs}

private theorem testedValue [SupportsPure extras ctx.store] {n limit : Nat} {xi : ExternalCalls}
    {ge : genv} {fn : function} {k : cont} {e : env} {le le' : temp_env} {m : mem}
    {code : statement} {post : Post}
    (steps : Silent xi ge (n+1) (.State fn code k e le m) (.State fn .Sskip k e le' m))
    (bound : n ≤ limit) (finish : post E0 le' m) (size : Nat) :
    Executes (required extras) (withExtras (testedCosts limit) ctx.store) size xi ge fn k e le m code post := by
  have run : standard.Guarantees (testedCosts limit) size xi ge (.State fn code k e le m)
      (Pure (.State fn code k e le m) (n+1) (.State fn .Sskip k e le' m)) :=
    (pure_steps steps).weaken fun _ _ h =>
      ⟨h,standard_iff.mpr (h.budget.relax (Nat.succ_le_succ bound) (Nat.le_refl _) (Nat.le_refl _))⟩
  apply Total.weaken (include_context (ctx := ctx) (extras := extras) run)
  exact fun _ _ h => ⟨⟨_, _, h.1.result, h.1.silent.symm ▸ finish⟩, h.2⟩

/-- A pointer can be computed independently of any load. The input may
select a different live generation and count on each invocation. -/
def certifyPointerIn {heap : I → CHeap Heap.scalarTarget} {count : I → Int}
    (ctx : ScopedDraft scope) (resources : CExpr.ResourceProof ctx a)
    (extras : Rules ctx.rs) [SupportsPure extras ctx.store]
    (size : I → Nat) (path : Heap.Pointer d a) (dst : ident)
    (ref : ∀ i, CDynamicMemoryBlock (heap i) ⟨d,count i⟩)
    (run : ∀ i, Heap.Pointer.EvalIn (bindings i) (count i).toNat (start i) path (pos i) (tests i))
    (fresh : ∀ i, path.Fresh dst (bindings i)) :
    Certified ctx extras a
      (fun src code => src = a ∧ code = path.addressCode dst ∧
        ∀ i, Heap.Pointer.EvalIn (bindings i) (count i).toNat (start i) path (pos i) (tests i))
      (fun i : I × Heap.Blocks => size i.1)
      (fun i _ _ _ le m => path.Ready (bindings i.1) i.2 (ref i.1) (start i.1) le m)
      (fun i le m tr le' after =>
        let out := Heap.ptrValue d (i.2 (ref i.1).id) (pos i.1)
        tr = E0 ∧ after = m ∧ le' = PTree.set dst out le ∧ PTree.get dst le' = some out ∧
        path.Ready (bindings i.1) i.2 (ref i.1) (start i.1) le' after ∧
        Heap.Pointer.Address i.2 (ref i.1) (pos i.1) after) := by
  refine ⟨resources.transfer rfl, path.addressCode dst, testedCosts path.testsBound, ⟨rfl,rfl,run⟩, ?_⟩
  rintro ⟨i,ids⟩ xi ge fn k e le m ready
  obtain ⟨addr, steps⟩ := Heap.Pointer.form (run i) ready dst xi ge fn k e
  exact testedValue (ctx := ctx) (extras := extras) steps (run i).bounds.2.2
    ⟨rfl,rfl,rfl,PTree.gss _ _ _, ready.keep (fresh i) _,addr⟩ _

/-- The source lookup and the selected target address must use the same
element. A missing or uninitialized value cannot supply the input. -/
def certifyPointerReadIn (ctx : ScopedDraft scope) (resources : CExpr.ResourceProof ctx (.deref a))
    (extras : Rules ctx.rs)
    [SupportsPure extras ctx.store] (size : I → Nat)
    (path : Heap.Pointer d a) (dst : ident) (input : I → Heap.Input d)
    (run : ∀ i, Heap.Pointer.EvalIn (bindings i) (input i).count.toNat (start i)
      path (input i).index.toNat (tests i))
    (fresh : ∀ i, path.Fresh dst (bindings i)) :
    Certified ctx extras (.deref a)
      (fun src code => src = .deref a ∧ code = path.readCode dst ∧
        ∀ i, let x := input i
          Heap.Pointer.EvalIn (bindings i) x.count.toNat (start i) path x.index.toNat (tests i) ∧
          Heap.read? x.contents x.ref x.index = some x.value ∧ scalarRange d.kind x.value)
      (fun i : I × Heap.Blocks => size i.1)
      (fun i _ _ _ le m => let x := input i.1
        path.Ready (bindings i.1) i.2 x.ref (start i.1) le m ∧ Heap.Agrees x.heap x.contents i.2 m)
      (fun i le m tr le' after =>
        let x := input i.1
        tr = E0 ∧ after = m ∧ le' = PTree.set dst (scalarDatum d.kind x.value) le ∧
        (PTree.get dst le').bind (readBack d.kind) = some x.value ∧
        path.Ready (bindings i.1) i.2 x.ref (start i.1) le' after ∧
        Heap.Pointer.Address i.2 x.ref x.index.toNat after ∧ x.index.toNat < x.count.toNat) := by
  refine ⟨resources.transfer rfl, path.readCode dst, testedCosts path.testsBound,
    ⟨rfl,rfl,fun i => ⟨run i, (input i).read, (input i).range⟩⟩, ?_⟩
  rintro ⟨i,ids⟩ xi ge fn k e le m ⟨ready,agree⟩
  obtain ⟨addr, inside, steps⟩ := Heap.Pointer.read (input := input i) (run i) ready agree dst xi ge fn k e
  refine testedValue (ctx := ctx) (extras := extras) steps (run i).bounds.2.2
    ⟨rfl,rfl,rfl,?_,ready.keep (fresh i) _,addr,inside⟩ _
  erw [PTree.gss, Option.bind_some]
  exact read_back (input i).range

/-- The pointer computation and integer expression both refer to the same
initial bindings. All tests precede the assignment. The known contents
for the selected element are updated by the destination conversion. -/
def certifyPointerStoreIn {src dst : IntegerDecl} {value : I → Int}
    {p : CExpr (ScopedDraft scope) (CPointerType (ScalarDecl.integer dst).type)}
    (ctx : ScopedDraft scope) (extras : Rules ctx.rs)
    (path : Heap.Pointer (.integer dst) p) [Supports (guardedStoreHistory path.testsBound) extras ctx.store]
    (size : I → Nat) (dest : I → Heap.Destination (.integer dst))
    (rhs : CheckedInteger (ScopedDraft scope) bindings src value)
    (resources : CExpr.ResourceProof ctx (.deref p) (storeRhs rhs.term.expr))
    (run : ∀ i, Heap.Pointer.EvalIn (bindings i) (dest i).count.toNat (start i)
      path (dest i).index.val (tests i)) :
    Certified ctx extras (.deref p) (write := storeRhs rhs.term.expr)
      (fun source code => source = .deref p ∧
        (∃ arg, IntegerCorrect src rhs.term.expr bindings value arg ∧ code = path.storeCode arg) ∧
        ∀ i, Heap.Pointer.EvalIn (bindings i) (dest i).count.toNat (start i) path
          (dest i).index.val (tests i))
      size
      (fun i _ _ _ le m => let x := dest i
        path.Ready (bindings i) x.ids x.ref (start i) le m ∧ Heap.Agrees x.heap x.contents x.ids m)
      (fun i le m tr le' after =>
        let x := dest i
        let z := convertInt dst.kind (value i)
        tr = E0 ∧ le' = le ∧ Heap.Store x.ids m x.ref x.index z after ∧
        path.Ready (bindings i) x.ids x.ref (start i) le' after ∧
        Heap.Agrees x.heap (Heap.write x.contents x.ref x.index z) x.ids after ∧
        Heap.read? (Heap.write x.contents x.ref x.index z) x.ref x.index.val = some z) := by
  let arg := certifyInteger rhs
  refine ⟨resources.transfer rfl, path.storeCode arg.val, testedCosts path.testsBound,
    ⟨rfl,⟨_,arg.property,rfl⟩,run⟩, ?_⟩
  rintro i xi ge fn k e le m ⟨ready,agree⟩
  obtain ⟨range, _, eval⟩ := arg.property.evaluate i
  have cast := int_cast src.kind dst.kind range m
  rw [← arg.property.type_correct] at cast
  obtain ⟨after, _, store, kept, updated, _, _, steps, step⟩ :=
    Heap.Pointer.assign (dest := dest i) (run i) ready agree (z := convertInt dst.kind (value i))
      (convert_range _ _) (eval ready.ints ge e m) cast xi fn k
  exact Executes.guardedStore (ctx := ctx) (extras := extras) steps (run i).bounds.2.2 store step
    ⟨rfl,rfl,store,kept,updated,Heap.read_write _ _ _ _⟩ _

end LeanC.Native.Resource
