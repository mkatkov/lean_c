import LeanC.Native.ScalarStorage
import LeanC.Native.HeapCoverage
import LeanC.Native.CertifiedOffset
import LeanC.Native.Coverage

namespace LeanC.Native.Heap.Pointer
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope : List Type} {ctx : ScopedDraft scope} {I : Type u} {d : ScalarDecl}
    {ptr : CExpr (ScopedDraft scope) (CPointerType d.type)} {p : Pointer d ptr}
    {env : I → IntegerBindings} {first atPos : I → Nat}
    {heap : I → CHeap scalarTarget} {len : I → Int}
    {ref : ∀ i, CDynamicMemoryBlock (heap i) ⟨d,len i⟩}

theorem freshResult (p : Pointer d ptr) (b : IntegerBindings) :
    Fresh p (tempId scope.length) (b.inScope scope) := by
  obtain ⟨lt,_⟩ := List.getElem?_eq_some_iff.mp p.root.declared
  exact ⟨fun eq => Nat.ne_of_lt lt (tempId_injective eq),b.fresh scope⟩

/-- The assignment slot is chosen from the scope. The root pointer is
installed alongside the finite integer bindings, preserving every one. -/
theorem Defined.ready (h : Defined p env ref first atPos) (i : I)
    {ids : Blocks} {m : mem} (world : Realizes (heap i) ids m) :
    ∃ le, Ready p ((env i).inScope scope) ids (ref i) (first i) le m := by
  let v := ptrValue d (ids (ref i).id) (first i)
  let ints := (env i).temps scope.length
  refine ⟨PTree.set (tempId p.root.toNat) v ints,world,?_,PTree.gss _ _ _⟩
  intro j kind z found
  have apart : tempId j ≠ tempId p.root.toNat := by
    intro eq
    have some := (IntegerBindings.inScope_slot found).2
    rw [tempId_injective eq,h.separate] at some
    contradiction
  exact (PTree.gso v ints apart).trans ((env i).initialized scope _ _ _ found)

/-- Choose an evaluation derivation only for the logical certificate.
The emitted code and transition bound are functions of the tree alone. -/
private theorem evaluation (h : Defined p env ref first atPos) (i : I) :
    EvalIn ((env i).inScope scope) (len i).toNat (first i) p (atPos i) (h.run i).choose :=
  (h.run i).choose_spec.inScope

/-- Correct for every matching heap, with arbitrary generation identities. -/
def Prepared.assign (h : Prepared ctx p env ref first atPos)
    (size : I → Nat) (extras : Rules ctx.rs) [SupportsPure extras ctx.store] :=
  Certified.fromProof (p.addressCode (tempId scope.length)) (testedCosts p.testsBound)
    ⟨certifyPointerIn ctx h.resources extras size p (tempId scope.length)
      (bindings := fun i => (env i).inScope scope) (start := first) (pos := atPos)
      (tests := fun i => (h.defined.run i).choose) ref (evaluation h.defined)
      (fun i => freshResult p (env i)),rfl,rfl⟩

variable {input : I → Input d}

def PreparedRead.assign (h : PreparedRead ctx p env first input)
    (size : I → Nat) (extras : Rules ctx.rs) [SupportsPure extras ctx.store] :=
  Certified.fromProof (p.readCode (tempId scope.length)) (testedCosts p.testsBound)
    ⟨certifyPointerReadIn ctx h.resources extras size p (tempId scope.length) input
      (bindings := fun i => (env i).inScope scope) (start := first)
      (tests := fun i => (h.defined.run i).choose) (evaluation h.defined)
      (fun i => freshResult p (env i)),rfl,rfl⟩

private def witnessGlobals : genv :=
  globalenv ⟨[],[],tempId 0,[],PTree.empty _,rfl⟩

/-- The heap correspondence remains general in assign. For delivery,
construct a witness of existence after any chosen initial memory. -/
theorem Prepared.covered (h : Prepared ctx p env ref first atPos)
    (size : I → Nat) (extras : Rules ctx.rs) [SupportsPure extras ctx.store]
    (initial : mem := Mem.empty) :
    ((h.assign size extras).atInputs (fun i => (i,frameBlock initial.nextblock))).Covered := by
  refine ⟨h.defined.domain,?_⟩
  intro i
  obtain ⟨m,world⟩ := realizeHeap (Genv.to_senv witnessGlobals.genv_genv) initial (heap i) (Nat.le_refl _)
  obtain ⟨le,ready⟩ := h.defined.ready i world
  exact ⟨Main.noProviders,witnessGlobals,empty_env,le,m,ready⟩

theorem PreparedRead.covered (h : PreparedRead ctx p env first input)
    (size : I → Nat) (extras : Rules ctx.rs) [SupportsPure extras ctx.store]
    (initial : mem := Mem.empty) :
    ((h.assign size extras).atInputs (fun i => (i,frameBlock initial.nextblock))).Covered := by
  refine ⟨h.defined.domain,?_⟩
  intro i
  obtain ⟨m,world,agree⟩ :=
    (contents_iff (Genv.to_senv witnessGlobals.genv_genv) initial).mp (h.valid i)
  obtain ⟨le,ready⟩ := h.defined.ready i world
  exact ⟨Main.noProviders,witnessGlobals,empty_env,le,m,ready,agree⟩

variable {src dst : IntegerDecl} {z : I → Int}
    {dest : CExpr (ScopedDraft scope) (CPointerType (ScalarDecl.integer dst).type)}
    {path : Pointer (.integer dst) dest}
    {out : ∀ i, CDynamicMemoryBlock (heap i) ⟨.integer dst,len i⟩}
    {element : ∀ i, Fin (len i).toNat} {contents : I → Contents}
    {rhs : CheckedInteger (ScopedDraft scope) env src z}

/-- The source contract controls the destination and operand. The same
code works with any mapping between source generations and blocks. -/
def PreparedStore.assign (h : PreparedStore ctx path out first element contents rhs)
    (size : I → Nat) (extras : Rules ctx.rs)
    [Supports (guardedStoreHistory path.testsBound) extras ctx.store]
    (ids : I → Blocks) :=
  let arg : CheckedInteger (ScopedDraft scope) (fun i => (env i).inScope scope) src z :=
    ⟨rhs.term,fun i => (rhs.evaluates i).inScope⟩
  Certified.fromProof (path.storeCode (certifyInteger arg).val) (testedCosts path.testsBound)
    ⟨certifyPointerStoreIn ctx extras path size
      (fun i => ⟨heap i,len i,out i,element i,contents i,ids i⟩)
      arg h.resources (start := first) (tests := fun i => (h.defined.run i).choose)
      (evaluation h.defined),rfl,rfl⟩

theorem PreparedStore.covered (h : PreparedStore ctx path out first element contents rhs)
    (size : I → Nat) (extras : Rules ctx.rs)
    [Supports (guardedStoreHistory path.testsBound) extras ctx.store]
    (initial : mem := Mem.empty) :
    (h.assign size extras (fun _ => frameBlock initial.nextblock)).Covered := by
  refine ⟨h.defined.domain,?_⟩
  intro i
  obtain ⟨m,world,agree⟩ :=
    (contents_iff (Genv.to_senv witnessGlobals.genv_genv) initial).mp (h.valid i)
  obtain ⟨le,ready⟩ := h.defined.ready i world
  exact ⟨Main.noProviders,witnessGlobals,empty_env,le,m,ready,agree⟩

open LeanC.Native.Aggregate
open CompCert4Lean.Common.Events (E0)

variable {scope : List Type} {ctx : ScopedDraft scope} {I : Type u} {d : ScalarDecl}
    {env : I → IntegerBindings} {value : I → d.Value}
    {rhs : CheckedScalarExpr (ScopedDraft scope) env d value .x86_64}
variable {dest : CExpr (ScopedDraft scope) (CPointerType d.type)} {path : Pointer d dest}
    {heap : I → CHeap scalarTarget} {len : I → Int}
    {out : ∀ i, CDynamicMemoryBlock (heap i) ⟨d,len i⟩} {first : I → Nat}
    {element : ∀ i, Fin (len i).toNat} {contents : I → Contents}

/-- Source assignment through an arbitrarily nested checked displacement.
Selection, operand evaluation and assignment all use the original inputs. -/
def PreparedScalarStore.assign (h : PreparedScalarStore ctx path out first element contents rhs)
    (size : I → Nat) (extras : Rules ctx.rs)
    [Supports (guardedStoreHistory path.testsBound) extras ctx.store] (ids : I → Blocks) :
    Certified ctx extras (.deref dest) (write := storeRhs rhs.term.expr)
      (fun src code => src = .deref dest ∧
        (∃ arg, ScalarExprCorrect d rhs.term.expr (fun i => (env i).inScope scope) value arg ∧
          code = path.storeCode arg) ∧
        ∀ i, ∃ n, EvalIn ((env i).inScope scope) (len i).toNat (first i) path (element i).val n)
      size
      (fun i _ _ _ le m => Ready path ((env i).inScope scope) (ids i) (out i) (first i) le m ∧
        Agrees (heap i) (contents i) (ids i) m)
      (fun i le m tr le' after =>
        let z := d.stored (value i)
        tr = E0 ∧ le' = le ∧ ScalarResult d (d.observe (value i)) (scalarDatum d.kind z) ∧
        Store (ids i) m (out i) (element i) z after ∧
        Ready path ((env i).inScope scope) (ids i) (out i) (first i) le' after ∧
        Agrees (heap i) (h.updated i).contents (ids i) after ∧
        read? (h.updated i).contents (out i) (element i).val = some z) := by
  let arg := certifyScalarExpr rhs.inScope
  refine ⟨h.resources.transfer rfl,path.storeCode arg.val,testedCosts path.testsBound,
    ⟨rfl,⟨_,arg.property,rfl⟩,fun i => ⟨_,evaluation h.defined i⟩⟩,?_⟩
  rintro i xi ge fn k e le m ⟨ready,agree⟩
  obtain ⟨_,rep,eval⟩ := (arg.property.evaluate i).result
  cases scalar_stored rep
  have range := d.stored_range (value i)
  have cast := scalar_cast d range m
  rw [← arg.property.type_correct,scalar_unqualified] at cast
  have ev := evaluation h.defined i
  let target : Destination d := ⟨heap i,len i,out i,element i,contents i,ids i⟩
  obtain ⟨after,_,stored,kept,updated,_,_,steps,step⟩ :=
    Pointer.assign (dest := target) (z := d.stored (value i)) ev ready agree range
      (eval ready.ints ge e m) cast xi fn k
  exact Executes.guardedStore (ctx := ctx) (extras := extras) steps ev.bounds.2.2 stored step
    ⟨rfl,rfl,rep,stored,kept,updated,(h.written i).2⟩ _

theorem PreparedScalarStore.covered (h : PreparedScalarStore ctx path out first element contents rhs)
    (size : I → Nat) (extras : Rules ctx.rs)
    [Supports (guardedStoreHistory path.testsBound) extras ctx.store] (initial : mem := Mem.empty) :
    (h.assign size extras (fun _ => frameBlock initial.nextblock)).Covered := by
  refine ⟨h.defined.domain,?_⟩
  intro i
  obtain ⟨m,world,agree⟩ :=
    (contents_iff (Genv.to_senv witnessGlobals.genv_genv) initial).mp (h.valid i)
  obtain ⟨le,ready⟩ := h.defined.ready i world
  exact ⟨Main.noProviders,witnessGlobals,empty_env,le,m,ready,agree⟩

end LeanC.Native.Heap.Pointer
