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

theorem freshAt (p : Pointer d ptr) (b : IntegerBindings) (n : Nat) (ok : scope.length ≤ n) :
    Fresh p (tempId n) (b.inScope scope) := by
  refine ⟨atRoot_all (fun r eq => ?_),fun j t x found eq => ?_⟩
  · exact Nat.ne_of_lt (Nat.lt_of_lt_of_le (List.getElem?_eq_some_iff.mp r.declared).1 ok)
      (tempId_injective eq)
  · exact Nat.ne_of_lt (Nat.lt_of_lt_of_le (IntegerBindings.inScope_slot found).1 ok)
      (tempId_injective eq)

theorem freshResult (p : Pointer d ptr) (b : IntegerBindings) :
    Fresh p (tempId scope.length) (b.inScope scope) :=
  freshAt p b _ (Nat.le_refl _)

/-- Installing one selected pointer preserves every declared integer
input. Other pointer slots can have been initialized already. -/
private theorem install {i : I} {ids : Blocks} {m : mem} (world : Realizes (heap i) ids m)
    (h : Defined p env ref first atPos)
    (slot : CVarRef (ScopedDraft scope) (CPointerType d.type))
    (root : ∀ P, p.atRoot (env i) P ↔ P slot)
    {le : temp_env} (matched : IntegerMatches ((env i).inScope scope) le) :
    Ready p ((env i).inScope scope) ids (ref i) (first i)
      (PTree.set (tempId slot.toNat) (ptrValue d (ids (ref i).id) (first i)) le) m := by
  have separate := (root _).mp (h.separate i)
  obtain ⟨_,run⟩ := h.run i
  refine ⟨world,?_,(run.root_inScope _).mpr ((root _).mpr (PTree.gss _ _ _))⟩
  intro j kind z found
  have apart : tempId j ≠ tempId slot.toNat := by
    intro eq
    have some := (IntegerBindings.inScope_slot found).2
    rw [tempId_injective eq,separate] at some
    contradiction
  exact (PTree.gso _ _ apart).trans (matched _ _ _ found)

theorem Defined.ready (h : Defined p env ref first atPos) (i : I)
    {ids : Blocks} {m : mem} (world : Realizes (heap i) ids m) :
    ∃ le, Ready p ((env i).inScope scope) ids (ref i) (first i) le m := by
  obtain ⟨_,run⟩ := h.run i
  obtain ⟨r,root⟩ := run.root
  exact ⟨_,install world h r root ((env i).initialized scope)⟩

/-- This source condition characterizes simultaneous entry states in
every realizing heap. An inconsistent shared slot cannot be hidden by
vacuous target preconditions or by wrapping an address. -/
theorem Defined.readyPair_iff {addr : CExpr (ScopedDraft scope) (CPointerType d.type)}
    {q : Pointer d addr} {otherLen : I → Int} {start pos : I → Nat}
    {other : ∀ i, CDynamicMemoryBlock (heap i) ⟨d,otherLen i⟩}
    (left : Defined p env ref first atPos) (right : Defined q env other start pos)
    (i : I) {ids : Blocks} {m : mem} (world : Realizes (heap i) ids m) :
    (∃ le, Ready p ((env i).inScope scope) ids (ref i) (first i) le m ∧
      Ready q ((env i).inScope scope) ids (other i) (start i) le m) ↔
    p.RootsAgree env ref first q other start i := by
  obtain ⟨_,a⟩ := left.run i
  obtain ⟨_,b⟩ := right.run i
  obtain ⟨r,root⟩ := a.root
  obtain ⟨s,next⟩ := b.root
  have alias := world.alias_iff (ref i) (other i) a.bounds.1 b.bounds.1
  rw [RootsAgree,root,next]
  constructor
  · rintro ⟨le,lhs,rhs⟩ eq
    have one := (root _).mp ((a.root_inScope _).mp lhs.base)
    have two := (next _).mp ((b.root_inScope _).mp rhs.base)
    rw [eq] at one
    exact alias.mp (Option.some.inj (one.symm.trans two))
  · intro agree
    obtain ⟨le,ready⟩ := left.ready i world
    have installed := install world right s next ready.ints
    refine ⟨_,⟨world,installed.ints,(a.root_inScope _).mpr ((root _).mpr ?_)⟩,installed⟩
    by_cases eq : r.toNat = s.toNat
    · rw [eq,alias.mpr (agree eq)]
      exact PTree.gss _ _ _
    · have apart : tempId r.toNat ≠ tempId s.toNat := fun h => eq (tempId_injective h)
      exact (PTree.gso _ _ apart).trans ((root _).mp ((a.root_inScope _).mp ready.base))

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

def PreparedRead.assignAt (h : PreparedRead ctx p env first input)
    (size : I → Nat) (extras : Rules ctx.rs) [SupportsPure extras ctx.store]
    (n : Nat) (fresh : scope.length ≤ n) :=
  Certified.fromProof (p.readCode (tempId n)) (testedCosts p.testsBound)
    ⟨certifyPointerReadIn ctx h.resources extras size p (tempId n) input
      (bindings := fun i => (env i).inScope scope) (start := first)
      (tests := fun i => (h.defined.run i).choose) (evaluation h.defined)
      (fun i => freshAt p (env i) n fresh),rfl,rfl⟩

def PreparedRead.assign (h : PreparedRead ctx p env first input)
    (size : I → Nat) (extras : Rules ctx.rs) [SupportsPure extras ctx.store] :=
  h.assignAt size extras scope.length (Nat.le_refl _)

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

open CompCert4Lean.Common.ExternalCalls (ExternalCalls)

/-- Exactly the admitted source paths have covered delivery. The same
statement works for every input, including different selected slots,
allocation generations and one-past addresses. -/
theorem coverage (ctx : ScopedDraft scope) (ptr : CExpr (ScopedDraft scope) (CPointerType d.type))
    (env : I → IntegerBindings) (ref : ∀ i, CDynamicMemoryBlock (heap i) ⟨d,len i⟩)
    (first atPos : I → Nat) :
    (∃ (p : Pointer d ptr) (h : Prepared ctx p env ref first atPos) (code : statement),
      (∀ (size : I → Nat) (extras : Rules ctx.rs) [SupportsPure extras ctx.store] (initial : mem),
        ∃ w : ((h.assign size extras).atInputs (fun i => (i,frameBlock initial.nextblock))).Covered,
          w.deliver.val = code) ∧
      ∀ i, ∃ r n work,
        (∀ P, p.atRoot (env i) P ↔ P r) ∧
        (∀ j t, EvalIn (env i) (len i).toNat (first i) p j t ↔ j = atPos i ∧ t = n) ∧
        (∀ size, p.pathCost (env i) size = CExpr.Usage.exactCost work 0 ∧ work ≤ exprTimeFn ptr size) ∧
        ∀ {ids le m}, Ready p ((env i).inScope scope) ids (ref i) (first i) le m →
          Address ids (ref i) (atPos i) m ∧
          ∀ (xi : ExternalCalls) (ge : genv) (fn : function) (k : cont)
              (e : CompCert4Lean.Cfrontend.Clight.env),
            let dst := tempId scope.length
            let v := ptrValue d (ids (ref i).id) (atPos i)
            let s := state.State fn code k e le m
            (∃ a, typeof a = ptrType d ∧ ExactValue ge e le m a v ∧
              Silent xi ge n s (.State fn (.Sset dst a) k e le m)) ∧
            Silent xi ge (n+1) s (.State fn .Sskip k e (PTree.set dst v le) m)) ↔
    Nonempty I ∧ ctx.admits ptr ∧ ∃ p : Pointer d ptr, ∀ i,
      p.atRoot (env i) (fun r => env i r.toNat = none) ∧
        ∃ n, EvalIn (env i) (len i).toNat (first i) p (atPos i) n := by
  constructor
  · rintro ⟨p,h,_⟩
    exact ⟨h.defined.domain,h.resources.admission,p,fun i => ⟨h.defined.separate i,h.defined.run i⟩⟩
  · rintro ⟨domain,ok,p,run⟩
    have h : Prepared ctx p env ref first atPos :=
      ⟨⟨domain,fun i => (run i).1,fun i => (run i).2⟩,.ofAdmission ok⟩
    refine ⟨p,h,p.addressCode (tempId scope.length),fun size extras _ initial =>
      ⟨h.covered size extras initial,rfl⟩,?_⟩
    intro i
    obtain ⟨n,ev⟩ := (run i).2
    obtain ⟨r,root⟩ := ev.root
    obtain ⟨work,path⟩ := ev.exactPath
    refine ⟨r,n,work,root,?_,?_,?_⟩
    · intro j t
      exact ⟨fun other => other.unique ev,by rintro ⟨rfl,rfl⟩; exact ev⟩
    · intro size
      have here : p.pathCost (env i) size work 0 := by rw [path]; exact ⟨rfl,rfl⟩
      exact ⟨path size,((ptr.usage_fits size).2 (p.pathCost_subset _ _ here)).1⟩
    · intro ids le m ready
      refine ⟨address ev.inScope ready,fun xi ge fn k e => ?_⟩
      exact ⟨selected ev.inScope ready.ints ready.base _ xi ge fn k e m,
        (form ev.inScope ready _ xi ge fn k e).2⟩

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
  let arg := rhs.inScope
  Certified.fromProof (path.storeCode (lowerInteger arg.term.tree)) (testedCosts path.testsBound)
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
  have arg := scalar_expr_lowering rhs.inScope
  refine ⟨h.resources.transfer rfl,path.storeCode (lowerScalarExpr rhs.term),testedCosts path.testsBound,
    ⟨rfl,⟨_,arg,rfl⟩,fun i => ⟨_,evaluation h.defined i⟩⟩,?_⟩
  rintro i xi ge fn k e le m ⟨ready,agree⟩
  obtain ⟨_,rep,eval⟩ := (arg.evaluate i).result
  cases scalar_stored rep
  have range := d.stored_range (value i)
  have cast := scalar_cast d range m
  rw [← arg.type_correct,scalar_unqualified] at cast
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
