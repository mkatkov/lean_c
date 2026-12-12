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

/-- Fix the storage witness supplied by the global environment. Preserve
the original expression, code, postcondition and every resource. -/
private def specialize {J : Type v} {extras : Rules ctx.rs} {size : I → Nat}
    {correct : CExpr (ScopedDraft scope) α → statement → Prop}
    {pre : Entry I} {post : I → temp_env → mem → Post}
    (c : Certified ctx extras base correct size pre post) (env : J → I) :
    Certified ctx extras base correct (fun j => size (env j))
      (fun j => pre (env j)) (fun j => post (env j)) :=
  ⟨c.resources,c.code,c.bounds,c.original,fun j => c.execute (env j)⟩

def Prepared.assign (h : Prepared ctx base lit)
    (extras : Rules ctx.rs) [SupportsPure extras ctx.store]
    (lits : List CheckedStaticLiteral := [lit]) (pos : Nat := 0)
    (found : lits[pos]? = some lit := by rfl) :=
  specialize (certifyStaticIn ctx extras base h.resources lit (poolId scope.length pos)
    (tempId scope.length) h.same) (fun _ : Unit => poolBlock scope.length found)

def PreparedIndex.assign (h : PreparedIndex ctx base lit j)
    (extras : Rules ctx.rs) [SupportsPure extras ctx.store]
    (lits : List CheckedStaticLiteral := [lit]) (pos : Nat := 0)
    (found : lits[pos]? = some lit := by rfl) :=
  specialize (certifyStaticIndexIn ctx extras base h.resources lit j (poolId scope.length pos)
    (tempId scope.length) h.same) (fun _ : Unit => poolBlock scope.length found)

variable {sz sg} {idx : CExpr (ScopedDraft scope) (CIntType sz sg)} {tree : Control idx}
    {env : I → IntegerBindings} {value : I → Int}

def PreparedRead.assign (h : PreparedRead ctx base lit tree env value)
    (size : I → Nat) (extras : Rules ctx.rs) [SupportsPure extras ctx.store]
    (lits : List CheckedStaticLiteral := [lit]) (pos : Nat := 0)
    (found : lits[pos]? = some lit := by rfl) :=
  specialize (certifyReadIn ctx extras size base lit tree (poolId scope.length pos)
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
