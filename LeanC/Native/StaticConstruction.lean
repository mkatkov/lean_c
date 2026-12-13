import LeanC.Native.ArrayElement
import LeanC.Native.Coverage
import LeanC.Native.StaticPool

/-!
Prepared source objects can be installed at any position in a checked
pool. A singleton is sufficient when no other globals are needed.
-/
namespace LeanC.Native.Static
open LeanC.Clight LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope : List Type} {ctx : ScopedDraft scope} {I : Type u}
    {α : Type} [IsCType α] {base : CExpr (ScopedDraft scope) α}
    {lit : CheckedStaticLiteral} {j : Fin lit.source.count}

def Prepared.assign (h : Prepared ctx base lit)
    (extras : Rules ctx.rs) [SupportsPure extras ctx.store]
    (lits : List CheckedStaticLiteral := [lit]) (pos : Nat := 0)
    (found : lits[pos]? = some lit := by rfl) :=
  Certified.atInputs (certifyStaticIn ctx extras base h.resources lit (poolId scope.length pos)
    (tempId scope.length) h.same) (fun _ : Unit => poolBlock scope.length found)

def PreparedIndex.assign (h : PreparedIndex ctx base lit j)
    (extras : Rules ctx.rs) [SupportsPure extras ctx.store]
    (lits : List CheckedStaticLiteral := [lit]) (pos : Nat := 0)
    (found : lits[pos]? = some lit := by rfl) :=
  Certified.atInputs (certifyStaticIndexIn ctx extras base h.resources lit j (poolId scope.length pos)
    (tempId scope.length) h.same) (fun _ : Unit => poolBlock scope.length found)

variable {sz sg} {idx : CExpr (ScopedDraft scope) (CIntType sz sg)} {tree : Control idx}
    {env : I → IntegerBindings} {value : I → Int}

def PreparedRead.assign (h : PreparedRead ctx base lit tree env value)
    (size : I → Nat) (extras : Rules ctx.rs) [SupportsPure extras ctx.store]
    (lits : List CheckedStaticLiteral := [lit]) (pos : Nat := 0)
    (found : lits[pos]? = some lit := by rfl) :=
  Certified.atInputs (certifyReadIn ctx extras size base lit tree (poolId scope.length pos)
    (tempId scope.length) (bindings := fun i => (env i).inScope scope) (value := value)
    h.inScope (fun i => (env i).fresh scope) h.same h.resources)
    (fun i : I => (i,poolBlock scope.length found))

theorem Prepared.covered (h : Prepared ctx base lit)
    (extras : Rules ctx.rs) [SupportsPure extras ctx.store]
    (lits : List CheckedStaticLiteral := [lit]) (pos : Nat := 0)
    (found : lits[pos]? = some lit := by rfl) :
    (h.assign extras lits pos found).Covered := by
  obtain ⟨_,e,entered,_,_,_,_,all⟩ := realized scope.length lits [] (Nat.zero_le _)
  obtain ⟨visible,_,live,_⟩ := all found
  exact ⟨inferInstance,fun _ =>
    ⟨Main.noProviders,_,e,PTree.empty _,entered,live,visible⟩⟩

theorem PreparedIndex.covered (h : PreparedIndex ctx base lit j)
    (extras : Rules ctx.rs) [SupportsPure extras ctx.store]
    (lits : List CheckedStaticLiteral := [lit]) (pos : Nat := 0)
    (found : lits[pos]? = some lit := by rfl) :
    (h.assign extras lits pos found).Covered := by
  obtain ⟨_,e,entered,_,_,_,_,all⟩ := realized scope.length lits [] (Nat.zero_le _)
  obtain ⟨visible,_,live,_⟩ := all found
  exact ⟨inferInstance,fun _ =>
    ⟨Main.noProviders,_,e,PTree.empty _,entered,live,visible⟩⟩

theorem PreparedRead.covered (h : PreparedRead ctx base lit tree env value)
    (size : I → Nat) (extras : Rules ctx.rs) [SupportsPure extras ctx.store]
    (lits : List CheckedStaticLiteral := [lit]) (pos : Nat := 0)
    (found : lits[pos]? = some lit := by rfl) :
    (h.assign size extras lits pos found).Covered := by
  obtain ⟨_,e,entered,_,_,_,_,all⟩ := realized scope.length lits [] (Nat.zero_le _)
  obtain ⟨visible,_,live,_⟩ := all found
  exact ⟨h.domain,fun i =>
    ⟨Main.noProviders,_,e,_,entered,⟨live,visible⟩,(env i).initialized scope⟩⟩

/-- Starting from declarations alone, construct the global memory, enter
a local frame, execute the one delivered statement on all inputs and
retain the same static contents after releasing the frame. -/
theorem PreparedRead.implements (h : PreparedRead ctx base lit tree env value)
    (size : I → Nat) (extras : Rules ctx.rs) [SupportsPure extras ctx.store]
    (lits : List CheckedStaticLiteral := [lit]) (pos : Nat := 0)
    (found : lits[pos]? = some lit := by rfl)
    (locals : List FrameDecl := []) (room : locals.length ≤ scope.length := by decide) :
    let prog := poolProgram scope.length lits
    let ge := globalenv prog
    let id := poolId scope.length pos
    let dst := tempId scope.length
    let b := poolBlock scope.length found
    let c := (h.covered size extras lits pos found).deliver
    ∃ initial e entered after,
      Genv.init_mem (image prog) = some initial ∧
      alloc_variables ge empty_env initial (Frame.locals locals) e entered ∧
      Mem.free_list entered (blocks_of_env ge e) = some after ∧
      Initialized ge id lit.source after b ∧
      ∀ i, let inputs := (env i).inScope scope
        IntegerMatches inputs ((env i).temps scope.length) ∧
        ∀ xi fn k le, IntegerMatches inputs le →
          let start := state.State fn c.val k e le entered
          Total xi ge start fun xs last =>
            let out := PTree.set dst (intValue lit.source.element.kind (value i)) le
            last = .State fn .Sskip k e out entered ∧
            (PTree.get dst out).bind (observeInt lit.source.element.kind) = some (value i) ∧
            IntegerMatches inputs out ∧ events xs = E0 ∧
            Budget start xs last (maxTests tree + 1) 0 0 ∧
            extras.Holds ctx.store (size i) start xs last := by
  intro prog ge id dst b c
  obtain ⟨initial,e,entered,after,init,alloc,freed,all⟩ := realized scope.length lits locals room
  obtain ⟨visible,_,live,kept⟩ := all found
  refine ⟨initial,e,entered,after,init,alloc,freed,kept,?_⟩
  intro i inputs
  refine ⟨(env i).initialized scope,?_⟩
  intro xi fn k le matched start
  apply Total.weaken (c.property.2.2.2.2 i xi ge fn k e le entered ⟨⟨live,visible⟩,matched⟩)
  intro xs last run
  obtain ⟨⟨le',m',finish,silent,rfl,preserved,rfl,read⟩,budget,extra⟩ := run
  exact ⟨finish,read,preserved,silent,budget,extra⟩

end LeanC.Native.Static

namespace LeanC.Native.Static
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.ObjectModel LeanC.Native.Aggregate
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Common.Memtype
open CompCert4Lean.Foundation.Numbers.Rocq.Coq (zOfInt)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {ge : genv} {id : ident} {s : StaticLiteral} {m : mem} {b : block}
    {contents : Fin s.count → Int}

theorem Initialized.writable (h : Initialized ge id s m b contents)
    (table : s.form ≠ .stringStorage) (i : Fin s.count) :
    Mem.valid_access m (chunk (literalKind s.form)) b (zOfInt (offset s i.val)) .Writable := by
  obtain ⟨allowed,aligned⟩ := Mem.load_valid_access _ _ _ _ _ (h.read i)
  refine ⟨fun byte inside => (h.permissions _ _ _).mpr
    ⟨((h.permissions _ _ _).mp (allowed byte inside)).1,?_⟩,aligned⟩
  have mode : access s = .Writable := by
    unfold access
    cases eq : s.form with
    | stringStorage => contradiction
    | tableStorage => rfl
  rw [mode]
  exact .perm_refl _

private theorem offset_eq (s : StaticLiteral) (i : Nat) :
    offset s i = elementOffset (.integer (.fixed (literalKind s.form))) 0 i := by
  simp only [offset,elementOffset,Heap.offset,Int.zero_add,Int.natCast_mul,Int.mul_comm (i : Int)]
  cases literalKind s.form <;> rfl

/-- A successful table store changes exactly the selected element.
This is the same disjoint-element proof used by aggregate arrays. -/
theorem Initialized.store (h : Initialized ge id s m b contents)
    (table : s.form ≠ .stringStorage) (i : Fin s.count) {z : Int}
    (range : InRange (literalKind s.form) z) :
    ∃ after, Mem.store (chunk (literalKind s.form)) m b (zOfInt (offset s i.val))
        (intValue (literalKind s.form) z) = some after ∧
      Initialized ge id s after b (fun j => if j = i then z else contents j) := by
  obtain ⟨after,write⟩ := Mem.valid_access_store _ _ _ _ (intValue (literalKind s.form) z)
    (h.writable table i)
  refine ⟨after,write,h.symbol,h.definition,Mem.store_valid_block_1 _ _ _ _ _ _ write _ h.valid,
    fun off k p => Iff.trans ⟨Mem.perm_store_2 _ _ _ _ _ _ write _ _ _ _,
      Mem.perm_store_1 _ _ _ _ _ _ write _ _ _ _⟩ (h.permissions off k p),?_,?_⟩
  · intro j
    split
    · exact range
    · exact h.range j
  · intro j
    change Mem.load _ _ _ (zOfInt (offset s j.val)) = _
    split
    · rename_i eq
      subst j
      rw [Mem.load_store_same _ _ _ _ _ _ write]
      exact congrArg some (scalar_roundtrip (k := .scalarInt (literalKind s.form)) range)
    · rename_i ne
      rw [← h.read j]
      change _ = Mem.load _ _ _ (zOfInt (offset s j.val))
      rw [offset_eq] at write ⊢
      exact load_other_element (d := .integer (.fixed (literalKind s.form)))
        (off := 0) (fun same => ne (Fin.ext same)) write

/-- Realize any permitted input by stores into the actual global block. -/
theorem Initialized.fill (h : Initialized ge id s m b contents)
    (table : s.form ≠ .stringStorage) (target : Fin s.count → Int)
    (valid : ∀ i, InRange (literalKind s.form) (target i)) :
    ∃ after, Initialized ge id s after b target := by
  have fillTo : ∀ n, n ≤ s.count → ∃ after, Initialized ge id s after b
      (fun j => if j.val < n then target j else contents j) := by
    intro n
    induction n with
    | zero =>
      intro _
      simp only [Nat.not_lt_zero,ite_false]
      exact ⟨_,h⟩
    | succ n ih =>
      intro lt
      obtain ⟨_,old⟩ := ih (by omega)
      obtain ⟨next,_,updated⟩ := old.store table ⟨n,lt⟩ (valid _)
      refine ⟨next,?_⟩
      have eq : (fun j : Fin s.count => if j = ⟨n,lt⟩ then target ⟨n,lt⟩
          else if j.val < n then target j else contents j) =
          (fun j => if j.val < n+1 then target j else contents j) := by
        funext j
        split
        · next same => subst j; exact (ite_eq_left (Nat.lt_succ_self n)).symm
        · rename_i diff
          have ne : j.val ≠ n := fun eq => diff (Fin.ext eq)
          split <;> split <;> first | rfl | omega
      rw [eq] at updated
      exact updated
  simpa only [Fin.isLt,ite_true] using fillTo s.count (Nat.le_refl _)

end LeanC.Native.Static
