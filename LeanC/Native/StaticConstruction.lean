import LeanC.Native.Procedure
import LeanC.Native.Writer
import LeanC.Native.Continuation
import LeanC.Native.Binding
import LeanC.Native.Traversal
import LeanC.Native.HeapAssignment
import LeanC.Native.EffectfulBranch
import LeanC.Native.CallResources
import LeanC.Native.ArrayElement
import LeanC.Native.Coverage
import LeanC.Native.StaticPool
import LeanC.Native.IntegerCall
import LeanC.Native.ScalarStorage
import LeanC.Native.BinaryInteger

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
  apply Total.weaken (c.property.execute i xi ge fn k e le entered ⟨⟨live,visible⟩,matched⟩)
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

namespace LeanC.Native.Static.Copy
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.ObjectModel LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Foundation.Numbers.Rocq.Coq (zOfInt)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {I : Type u} {scope : List Type} {ctx : ScopedDraft scope}
    {lit : CheckedStaticLiteral} {update : Contents lit → Contents lit} {observe : Contents lit → Int}

private def storeCode (id : ident) {u} (op : Write lit u) :=
  match u, op with
  | _, .copy src dst => statement.Sassign (indexCode id lit.source dst) (indexCode id lit.source src)

private def returnCode (id : ident) {v} (op : Observe lit v) :=
  match v, op with
  | _, .cell pick => intCastCode .s32 (indexCode id lit.source pick)

def fn {body : Returning lit update observe} {need : SourceRequirement}
    (_ready : Admitted body need) (id : ident) :=
  Main.functionOf [] (.Ssequence (body.action.fold (storeCode id) .Ssequence)
    (.Sreturn (some (returnCode id body.result))))

/-- Keep the exact sequence of successful CompCert stores. The right
subtree starts in the source and target states reached by the left. -/
def written {update : Contents lit → Contents lit} (action : SequentialProcess (Write lit) update) (s : Contents lit) (b : block)
    (m after : mem) : Prop :=
  match update, action with
  | _, .one (.copy src dst) =>
    Mem.store (chunk (literalKind lit.source.form)) m b (zOfInt (offset lit.source dst.val))
      (intValue (literalKind lit.source.form) (s src)) = some after
  | _, .seq (f := f) a c =>
    ∃ mid, written a s b m mid ∧ written c (f s) b mid after

theorem contents_after (action : SequentialProcess (Write lit) update)
    (writable : lit.source.form ≠ .stringStorage) {ge id m b s after}
    (init : Initialized ge id lit.source m b s) (run : written action s b m after) :
    Initialized ge id lit.source after b (update s) := by
  induction action generalizing s m after with
  | one op =>
    cases op with
    | copy src dst =>
      obtain ⟨_,write,next⟩ := init.store writable dst (init.range src)
      cases Option.some.inj (write.symm.trans run)
      exact next
  | seq _ _ l r =>
    obtain ⟨_,first,second⟩ := run
    exact r (l init first) second

def actionCost {rs : List Type} (action : SequentialProcess (Write lit) update)
    (rules : Rules rs) (tick : RStore rs) :=
  action.fold (fun _ => tick) (sequenceCost rules tick)

def bodyCost {rs : List Type} (body : Returning lit update observe)
    (rules : Rules rs) (tick : RStore rs) :=
  rules.seq tick (sequenceCost rules tick (actionCost body.action rules tick) tick)

private theorem perform (action : SequentialProcess (Write lit) update)
    (writable : lit.source.form ≠ .stringStorage)
    (extras : Rules ctx.rs) [Supports storeHistory extras ctx.store]
    {n : Nat} (tick : Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    {ge id m b} {s : Contents lit} (init : Initialized ge id lit.source m b s)
    (xi : ExternalCalls) (f : function) (c : cont) (le : temp_env) :
    Executes (required extras) (withExtras (actionCost action standard oneStepCosts)
      (actionCost action extras ctx.store)) n xi ge f c empty_env le m
      (action.fold (storeCode id) .Ssequence)
      (fun tr last after => tr = E0 ∧ last = le ∧ written action s b m after) := by
  induction action generalizing s m c le with
  | one op =>
    cases op with
    | copy src dst =>
      have arg := (index_current (le := le) lit init (PTree.gempty _ _) src rfl
        (integerLiteral_exact .u64 src.val)).2.2
      obtain ⟨unsigned,loc,_⟩ := index_current (le := le) lit init (PTree.gempty _ _) dst rfl
        (integerLiteral_exact .u64 dst.val)
      obtain ⟨after,write,_⟩ := init.store writable dst (init.range src)
      have cast := int_cast _ (literalKind lit.source.form) (init.range src) m
      rw [convert_preserves (init.range src)] at cast
      have step := Heap.assign_step loc (element_layout ge.genv_cenv (literalKind lit.source.form) 0).mode
        arg cast (after := after) (by rw [unsigned]; exact write) xi f c
      exact Executes.store (ctx := ctx) (extras := extras) write step ⟨rfl,rfl,write⟩ n
  | seq a d l r =>
    unfold actionCost
    rw [SequentialProcess.fold,SequentialProcess.fold,sequence_split]
    apply Executes.seq tick (l init _ le)
    rintro _ _ mid ⟨rfl,rfl,first⟩
    apply Total.weaken (r (contents_after a writable init first) c _)
    rintro xs last ⟨⟨_,after,done,silent,same,second⟩,budget⟩
    exact ⟨⟨_,_,done,silent,same,mid,first,second⟩,budget⟩

def outcome (body : Returning lit update observe) (s : Contents lit)
    (b : block) (m : mem) : ReturnPost :=
  fun tr v after => tr = E0 ∧ written body.action s b m after ∧
    v = intValue .s32 (body.run s).2

def steps (action : SequentialProcess (Write lit) update) :=
  action.fold (fun _ => 1) (fun x y => 1 + (x + (1 + y)))

theorem steps_eq (action : SequentialProcess (Write lit) update) :
    steps action + 2 = 3 * writes action := by
  induction action with
  | one => rfl
  | seq a b l r =>
    change 1 + (steps a + (1 + steps b)) + 2 = 3 * (writes a + writes b)
    omega

theorem action_standard (action : SequentialProcess (Write lit) update) :
    actionCost action standard oneStepCosts =
      Resource.costs ⟨fun _ => steps action⟩ CResource.zero CResource.zero := by
  induction action with
  | one => rfl
  | seq a b l r =>
    change sequenceCost standard oneStepCosts (actionCost a standard oneStepCosts)
      (actionCost b standard oneStepCosts) = _
    rw [l,r]
    rfl

theorem body_standard (body : Returning lit update observe) :
    bodyCost body standard oneStepCosts =
      Resource.costs ⟨fun _ => 3 * writes body.action + 2⟩ CResource.zero CResource.zero := by
  unfold bodyCost
  rw [action_standard]
  have eq : 1 + (1 + (steps body.action + (1 + 1))) = 3 * writes body.action + 2 := by
    have := steps_eq body.action
    omega
  exact congrArg (fun n => Resource.costs ⟨fun _ => n⟩ CResource.zero CResource.zero) eq

private theorem splitCost (body : Returning lit update observe) (extras : Rules ctx.rs) :
    withExtras (bodyCost body standard oneStepCosts) (bodyCost body extras ctx.store) =
    let tick := withExtras oneStepCosts ctx.store
    (required extras).seq tick (sequenceCost (required extras) tick
      (withExtras (actionCost body.action standard oneStepCosts)
        (actionCost body.action extras ctx.store)) tick) := by
  unfold bodyCost
  generalize actionCost body.action standard oneStepCosts = cost
  cases cost with | cons time rest =>
  cases rest with | cons space last =>
  cases last
  rfl

/-- The returned value is computed from the actual post-state of the
entire sequence. This proof is independent of the consuming expression. -/
theorem returns {body : Returning lit update observe}
    (ready : Admitted body ctx.requiresCost) (extras : Rules ctx.rs) [Supports storeHistory extras ctx.store]
    {n : Nat} (tick : Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    {ge id m b} {s : Contents lit} (init : Initialized ge id lit.source m b s) (xi : ExternalCalls) :
    Returns (required extras) (withExtras (bodyCost body standard oneStepCosts)
      (bodyCost body extras ctx.store)) n xi ge (.Internal (fn ready id)) [] m (outcome body s b m) := by
  rw [splitCost (ctx := ctx)]
  apply Returns.afterStatement tick (fun f c => perform (ctx := ctx) body.action ready.writable
    extras tick init xi f c _)
  rintro _ le after ⟨rfl,_,write⟩
  have next := contents_after body.action ready.writable init write
  obtain ⟨action,ret⟩ := body
  cases ret with
  | cell pick =>
    have val := (index_current (le := le) lit next (PTree.gempty _ _) pick rfl
      (integerLiteral_exact .u64 pick.val)).2.2
    have cast := int_cast _ .s32 (next.range pick) after
    have final := int_cast .s32 .s32 (convert_range .s32 (update s pick)) after
    rw [convert_preserves (convert_range .s32 (update s pick))] at final
    exact ⟨_,_,cast_exact (intType .s32) val cast,final,rfl,write,rfl⟩

variable {body : Returning lit update observe} {need : SourceRequirement}

/-- A single caller image supplies both global definitions for all inputs. -/
def linked (slots : Nat) {need : SourceRequirement} (ready : Admitted body need) : program :=
  let id := poolId slots 0
  let f := poolId slots 1
  ⟨[(id,.Gvar (global lit.source)),(f,.Gfun (.Internal (fn ready id)))],
    [],f,[],PTree.empty _,rfl⟩

theorem initialized (slots : Nat) {need : SourceRequirement} (ready : Admitted body need) :
    let p := linked slots ready
    let ge := globalenv p
    (∃ m, Genv.init_mem (image p) = some m ∧
      Initialized ge (poolId slots 0) lit.source m (tempId 0)) ∧
    Resolves ge empty_env (poolId slots 1) (.Internal (fn ready (poolId slots 0)))
      [] (intType .s32) := by
  intro p ge
  let table := PTree.set (poolId slots 0) (tempId 0) (PTree.empty ident)
  refine ⟨?_,rfl,PTree.gempty _ _,tempId 1,PTree.gss _ (tempId 1) table,rfl⟩
  have diff : poolId slots 0 ≠ poolId slots 1 := fun eq => Nat.zero_ne_one (poolId_injective eq)
  have installed : Installed p (poolId slots 0) lit.source := by
    apply CompCert4Lean.Common.AST.prog_defmap_norepet _ _ (image p) _ _
    · exact .cons _ (by change poolId slots 0 ∉ [poolId slots 1]; simp [diff]) (.cons _ List.not_mem_nil (.nil _))
    · exact .head _
  obtain ⟨m,init⟩ := init_exists p (by
    intro id v here
    cases here with
    | head => exact ⟨lit.source,rfl⟩
    | tail _ later => cases later with
      | tail _ last => cases last)
  obtain ⟨b,ready⟩ := global_initialized installed init
  have sym : Genv.find_symbol ge.genv_genv (poolId slots 0) = some (tempId 0) :=
    (PTree.gso (tempId 1) table diff).trans (PTree.gss _ _ _)
  cases Option.some.inj (ready.symbol.symm.trans sym)
  exact ⟨m,init,ready⟩

/-- The complete Clight image must start, and every start must implement
the source transition from the declared initializer. -/
def Implements (body : Returning lit update observe) (slots : Nat) (p : program) : Prop :=
  let s := element lit.source
  let ge := globalenv p
  (∃ start, initial_state p start) ∧
    ∀ start, initial_state p start → ∀ xi : ExternalCalls,
      Total xi ge start fun xs last =>
        final_state last (word (body.run s).2) ∧ events xs = E0 ∧
        written body.action s (tempId 0) (memoryOf start) (memoryOf last) ∧
        Initialized ge (poolId slots 0) lit.source (memoryOf last) (tempId 0) (body.run s).1 ∧
        Budget start xs last (3 * writes body.action + 2) 0 0

theorem correct (ready : Admitted body need) (slots : Nat) :
    Implements body slots (linked slots ready) := by
  obtain ⟨⟨m,init,live⟩,_⟩ := initialized slots ready
  let table := poolId slots 0
  let syms := PTree.set table (tempId 0)
    (PTree.empty ident)
  have entry : initial_state (linked slots ready)
      (.Callstate (.Internal (fn ready table)) [] .Kstop m) :=
    .intro (tempId 1) _ _ init
      (PTree.gss _ (tempId 1) syms) rfl rfl
  refine ⟨⟨_,entry⟩,?_⟩
  intro start begins xi
  cases Main.initial_unique entry begins
  let ctx : DraftCtx := { emptyDraft with requiresCost := need }
  have run := returns (ctx := ctx) ready .nil (standard_tick 0) live xi .Kstop rfl
  rw [body_standard] at run
  apply Total.weaken run
  rintro xs last ⟨⟨_,after,rfl,quiet,stores,rfl⟩,time,space,_⟩
  exact ⟨.intro _ _,quiet,stores,contents_after body.action ready.writable live stores,
    time,space.space,space.exit⟩

/-- There is a concrete matching memory for every valid input table,
including values different from the one used at program startup. -/
theorem covers (ready : Admitted body need) (slots : Nat) (s : Contents lit) (ok : Valid lit s) :
    ∃ m, Initialized (globalenv (linked slots ready)) (poolId slots 0)
      lit.source m (tempId 0) s := by
  obtain ⟨⟨_,_,init⟩,_⟩ := initialized slots ready
  exact init.fill ready.writable s ok

end LeanC.Native.Static.Copy

namespace LeanC
open Clight Native Native.Static
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def CFunc.StepsLowering (f : CFunc.{v}) : Prop :=
  ∃ (lit : CheckedStaticLiteral) (update : Contents lit → Contents lit) (observe : Contents lit → Int)
    (body : Returning lit update observe) (need : SourceRequirement) (ready : Admitted body need),
    f = CFunc.withSteps body ready ∧
    (∀ n, (f.usage n).Fits (f.declaredTime n) (f.declaredMem n) ∧
      f.declaredTime n = 5 * Copy.writes body.action + 4 ∧ f.declaredMem n = lit.source.count) ∧
    ∀ slots, Copy.Implements body slots (Copy.linked slots ready)

/-- The registry has a single function, its entry slot and exactly the
global storage declared by its typed body. No target proof is supplied. -/
def ProgramMeetsSpec.deliverSteps {p : CProgram.{v}} (spec : ProgramMeetsSpec p)
    {lit : CheckedStaticLiteral} {update observe} {body : Returning lit update observe}
    {need : SourceRequirement} (ready : Admitted body need)
    (only : programFuncs p = [CFunc.withSteps body ready])
    (pool : p.pool = [cellEntry lit]) :
    {code : program // Copy.Implements body 0 code ∧
      p.main = 0 ∧ programPoolCells p = lit.source.count ∧
      ∀ n, programWorstTime p n = 5 * Copy.writes body.action + 4 ∧
        programWorstMem p n = lit.source.count} := by
  refine ⟨Copy.linked 0 ready,Copy.correct ready 0,?_,?_,?_⟩
  · obtain ⟨f,h⟩ := spec.mainExists
    unfold programFindFunc at h
    rw [only] at h
    cases key : p.main with
    | zero => rfl
    | succ k => simp [key] at h
  · rw [programPoolCells,pool]
    rfl
  · intro n
    simp only [programWorstTime,programWorstMem,only,List.foldl_cons,List.foldl_nil,Nat.zero_max]
    exact Copy.body_costs body n

end LeanC

namespace LeanC
open Clight Native Native.Static Native.Resource Native.Aggregate
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.AST (ident globdef prog_defmap_norepet cc_default)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- A registered function with the requested signature resolves through
the actual CompCert global environment. -/
theorem Native.Static.resolvesFunction {p : program} {id : ident} {f : Clight.fundef} {tys ret}
    (unique : ((image p).prog_defs.map Prod.fst).Nodup)
    (here : (id,.Gfun f) ∈ (image p).prog_defs)
    (signature : Clight.type_of_fundef f = .Tfunction tys ret CompCert4Lean.Common.AST.cc_default) :
    Resolves (globalenv p) empty_env id f tys ret := by
  have installed := prog_defmap_norepet _ _ (image p) _ _ (Parameters.norepet unique) here
  obtain ⟨b,sym,found⟩ := (Genv.find_def_symbol _ _ (image p) _ _).mp installed
  refine ⟨signature,PTree.gempty _ _,b,sym,?_⟩
  rw [Genv.find_funct_find_funct_ptr _ _ _ _,Genv.find_funct_ptr_iff _ _ _ _ _]
  exact found

namespace CFunc.Body
variable {α : Type} [IsCType α] {e : CExpr DraftCtx α}

/-- Pass the selected value directly to Clight return. The closed frame
has no temporaries, parameters or local blocks. -/
def closedFunction (b : CFunc.Body [] e) : function :=
  Main.returning (scalarExprType b.decl) [] (b.consume (fun a => .Sreturn (some a)))

/-- The general parameter-frame compiler and the registered function
agree on the entire function, including every operand of the return. -/
theorem closedScalar {I : Type u} {d : ScalarDecl} {vs : I → IntegerCall.ParamValues []}
    {out : I → d.Value} {ctx : DraftCtx} (a : IntegerCall.ScalarBodyFor [] d vs out)
    (h : a.Prepared ctx.forReturn) :
    (CFunc.Body.scalar h).closedFunction = (IntegerCall.deliverScalar a h).val :=
  congrArg (Parameters.returnExpr [] (scalarExprType d)) (closed_scalar_slots a.term IntegerCall.slot).symm

theorem closedSignature (b : CFunc.Body [] e) :
    Clight.type_of_fundef (.Internal b.closedFunction) =
      .Tfunction [] (scalarExprType b.decl) cc_default := rfl

private theorem resultCast {d : ScalarDecl} {v seen} (observed : ScalarResult d seen v) (m : mem) :
    Cop.sem_cast v (scalarExprType d) (scalarExprType d) m = some v := by
  obtain ⟨_,range,rfl⟩ := scalar_result observed
  have eq := scalar_cast d range m
  rw [scalar_unqualified] at eq
  exact eq

/-- Entry and return are the only steps beyond the selected tests. -/
theorem closedReturns (b : CFunc.Body [] e) (i : b.inputs)
    (xi : ExternalCalls) (ge : genv) (k : cont) (m : mem) :
    ∃ n, n ≤ b.tests ∧ ∃ v : val, ScalarResult b.decl (b.decl.observe (b.value i)) v ∧
      Silent xi ge (n + 2) (.Callstate (.Internal b.closedFunction) [] k m)
        (.Returnstate v (call_cont k) m) := by
  obtain ⟨n,bound,v,observed,steps⟩ := (b.computes i).selected (fun a => .Sreturn (some a))
  have init : IntegerMatches ((b.bindings i).inScope []) (create_undef_temps []) := by
    intro j kind x found
    exact (Nat.not_lt_zero _ (IntegerBindings.inScope_slot found).1).elim
  obtain ⟨a,ty,read,path⟩ := steps init xi ge b.closedFunction k empty_env m
  have cast : Cop.sem_cast v (typeof a) (scalarExprType b.decl) m = some v := by
    rw [ty]
    exact resultCast observed m
  refine ⟨n,bound,v,observed,.next (Main.enterReturning ge _ _ _ m xi) rfl ?_⟩
  exact Control.join path (.next (Main.return_value b.closedFunction read cast xi) rfl (.done _))

private def invokeStatement (ty : Ctypes.type) (slot dst : Nat)
    (types : List Ctypes.type := []) (args : List expr := []) :=
  callCode (some (tempId dst)) (poolId 0 slot) types ty args

private def callStatement (body : CFunc.Body [] e) (slot : Nat) (dst : Nat := 0) :=
  invokeStatement (scalarExprType body.decl) slot dst

private def invokeThen (ty : Ctypes.type) (slot dst : Nat) (use : expr → statement)
    (types : List Ctypes.type := []) (args : List expr := []) :=
  statement.Ssequence (invokeStatement ty slot dst types args) (use (.Etempvar (tempId dst) ty))

private def callerFunction (body : CFunc.Body [] e) (slot : Nat) : function :=
  let ty := scalarExprType body.decl
  Main.returning ty [(tempId 0,ty)]
    (invokeThen ty slot 0 (fun a => .Sreturn (some a)))

private theorem resumeCall (xi : ExternalCalls) (ge : genv) (fn : function)
    (le : temp_env) (dst : Nat) (ret : statement) (k : cont) (v : val) (m : mem) :
    ∀ tr t, step1 xi ge (.Returnstate v (.Kcall (some (tempId dst)) fn empty_env le (.Kseq ret k)) m) tr t ↔
      tr = E0 ∧ t = .State fn .Sskip (.Kseq ret k) empty_env (PTree.set (tempId dst) v le) m := by
  intro tr t
  constructor
  · intro step; cases step; exact ⟨rfl,rfl⟩
  · rintro ⟨rfl,rfl⟩
    exact .step_returnstate _ _ _ _ _ _ _

/-- A call inside any operand dispatches to its own slot. Resume the
continuation in the same caller frame with only the result slot updated. -/
private theorem callThen {ty : Ctypes.type} {limit : Nat} {result : val → Prop} {slot : Nat} {ge : genv}
    {callee : function} {steps : Nat}
    (resolved : Resolves ge empty_env (poolId 0 slot) (.Internal callee) []
      ty) (xi : ExternalCalls) (k : cont) (m : mem)
    (returns : ∀ saved, ∃ n, n ≤ limit ∧ ∃ v : val,
      result v ∧
      Silent xi ge (n + steps) (.Callstate (.Internal callee) [] saved m)
        (.Returnstate v (call_cont saved) m))
    (fn : function) (le : temp_env) (dst : Nat) (ret : statement) :
    ∃ n, n ≤ limit ∧ ∃ v : val, result v ∧
      Silent xi ge (n + steps + 4)
        (.State fn (.Ssequence (invokeStatement ty slot dst) ret) k empty_env le m)
        (.State fn ret k empty_env (PTree.set (tempId dst) v le) m) := by
  let saved := cont.Kcall (some (tempId dst)) fn empty_env le (.Kseq ret k)
  obtain ⟨n,cap,v,obs,run⟩ := returns saved
  refine ⟨n,cap,v,obs,.next (Main.begin_sequence xi ge fn _ _ _ _ _ _) rfl
    (.next (resolved_entry resolved (ExactArgs.nil (le := le) (m := m)) xi fn (.Kseq ret k)
      (some (tempId dst))) rfl ?_)⟩
  exact Control.join (i := n+steps) (j := 2) run (.next (resumeCall xi ge fn le dst ret k v m) rfl
    (.next (Main.resume_sequence xi ge fn ret k _ _ _) rfl (.done _)))

private theorem callerReturns (body : CFunc.Body [] e) {slot : Nat} {ge : genv}
    {callee : function} {steps : Nat}
    (resolved : Resolves ge empty_env (poolId 0 slot) (.Internal callee) []
      (scalarExprType body.decl)) (i : body.inputs) (xi : ExternalCalls) (k : cont) (m : mem)
    (returns : ∀ saved, ∃ n, n ≤ body.tests ∧ ∃ v : val,
      ScalarResult body.decl (body.decl.observe (body.value i)) v ∧
      Silent xi ge (n + steps) (.Callstate (.Internal callee) [] saved m)
        (.Returnstate v (call_cont saved) m)) :
    ∃ n, n ≤ body.tests ∧ ∃ v : val, ScalarResult body.decl (body.decl.observe (body.value i)) v ∧
      Silent xi ge (n + (steps + 6)) (.Callstate (.Internal (body.callerFunction slot)) [] k m)
        (.Returnstate v (call_cont k) m) := by
  let ty := scalarExprType body.decl
  let fn := body.callerFunction slot
  let ret := statement.Sreturn (some (.Etempvar (tempId 0) ty))
  let le := create_undef_temps [(tempId 0,ty)]
  obtain ⟨n,cap,v,obs,run⟩ := callThen resolved xi k m returns fn le 0 ret
  have read : ExactValue ge empty_env (PTree.set (tempId 0) v le) m (.Etempvar (tempId 0) ty) v :=
    temp_exact ty (PTree.gss _ _ _)
  refine ⟨n,cap,v,obs,.next (Main.enterReturning ge _ _ _ m xi) rfl ?_⟩
  exact Control.join (i := n+steps+4) (j := 1) run
    (.next (Main.return_value fn read (resultCast obs m) xi) rfl (.done _))

end CFunc.Body

namespace CFunc.Body.Chain
variable {α : Type} [IsCType α] {term : CExpr DraftCtx α} {body : CFunc.Body.{v} [] term}
    {n : Nat} {dt dm : Nat → Nat} {cost : SourceCosts}

/-- Only the head is emitted here. Earlier functions live at their
own global slots, so calling them never copies their instructions. -/
def fn (path : body.Chain n dt dm (@cost)) : function := by
  cases path with
  | base => exact body.closedFunction
  | push _ _ ref _ _ => exact body.callerFunction ref.toNat

theorem fnSignature (path : body.Chain n dt dm (@cost)) :
    Clight.type_of_fundef (.Internal path.fn) =
      .Tfunction [] (scalarExprType body.decl) cc_default := by
  cases path <;> rfl

def Links (path : body.Chain n dt dm (@cost)) (ge : genv) : Prop := by
  induction path with
  | base => exact True
  | push prior _ ref _ _ rest =>
    exact Resolves ge empty_env (poolId 0 ref.toNat) (.Internal prior.fn) []
      (scalarExprType body.decl) ∧ rest

theorem run (path : body.Chain n dt dm (@cost)) {ge : genv}
    (links : path.Links ge) (i : body.inputs) (xi : ExternalCalls) (k : cont) (m : mem) :
    ∃ tests, tests ≤ body.tests ∧ ∃ v, ScalarResult body.decl (body.decl.observe (body.value i)) v ∧
      Silent xi ge (tests + (2 + 6*n)) (.Callstate (.Internal path.fn) [] k m)
        (.Returnstate v (call_cont k) m) := by
  induction path generalizing k with
  | base => exact body.closedReturns i xi ge k m
  | @push depth _ _ _ prior _ _ ref _ _ ih =>
    rw [Nat.mul_succ,← Nat.add_assoc 2]
    exact body.callerReturns (slot := ref.toNat) (steps := 2 + 6*depth)
      (callee := prior.fn) links.1 i xi k m (ih links.2)

end CFunc.Body.Chain

namespace CExpr.ComputesScalar
open Clight.IntegerModel Clight.ObjectModel

variable {globals : List Type} {ctx : ScopedDraft globals} {I : Type v} {d : ScalarDecl} {k : IntKind}
    {x : I → d.Value} {e : CExpr (ScopedDraft globals) d.type}

/-- Count the result temporaries that let both arms continue at a single
statement. Callees have their own frames. -/
def decisions {globals} {ctx : ScopedDraft globals} {I : Type v} {d : ScalarDecl} {x : I → d.Value} {e}
    (proof : ComputesScalar ctx d x e) : Nat :=
  match proof with
  | @ComputesScalar.scalar _ _ _ _d _ _ => 0
  | @ComputesScalar.call _ _ _ _ _ _ _ _ _ _ _ _ _kind _ _ _ _ => 0
  | @ComputesScalar.stored _ _ _ _ _ _ _d _ _ _ _ _ _ => 0
  | @ComputesScalar.apply _ _ _ _ _ _ _ _d _ _ _ _ _ args _ _ _ _ => (List.ofFn fun j => (args j).decisions).sum
  | .toFloat _ a | .fromFloat _ a _ | .floatCast _ a | @ComputesScalar.floatNeg _ _ _ _fmt _ _ a | .floatNot a
  | @ComputesScalar.convert _ _ _ _ _ _ _kind a | @ComputesScalar.unary _ _ _ _k _ _ _ _op _ a _ => a.decisions
  | @ComputesScalar.binary _ _ _ _ _ _dst _ _ _ _ _ _ l r _
  | @ComputesScalar.floatBinary _ _ _ _ _dst _ _ _ _ _ l r => l.decisions + r.decisions
  | @ComputesScalar.tern _ _ _ _ _k _ _ _ _ _ _ g t f _ => 1 + g.decisions + t.decisions + f.decisions
  | .land l r | .lor l r => 1 + l.decisions + r.decisions

/-- A decision writes one result in either branch. The rest of the
expression, including any further calls, occurs only once in the code. -/
private def joinValue (slot : Nat) (j : IntKind) (body : statement) (use : expr → statement) :=
  statement.Ssequence body (use (.Etempvar (tempId slot) (intType j)))

/-- Thread each operand's continuation into the next free range. This
fold only composes consumers. The enclosing call supplies the statement. -/
private def consumeMany : (n : Nat) → (Fin n → Nat → (expr → statement) → statement) →
    (Fin n → Nat) → Nat → (List expr → statement) → statement
  | 0, _, _, _, use => use []
  | n+1, emit, width, start, use =>
    emit 0 start fun a => consumeMany n (fun j => emit j.succ) (fun j => width j.succ)
      (start + width 0) (fun rest => use (a :: rest))

/-- A strict binary operation leaves the left result available while
the right operand executes in the following temporary range. -/
private def consumeBoth (left right : Nat → (expr → statement) → statement)
    (width : Nat) (node : expr → expr → expr) (start : Nat) (use : expr → statement) :=
  left start fun u => right (start + width) fun v => use (node u v)

/-- A computed call needs the same argument layouts for declarations,
offsets and statements. Keep lookup transparent in proofs. The compiler
can evaluate every argument once and share it across those uses. -/
private def shareArgs {n : Nat} {α β : Type} (f : Fin n → α) (use : (Fin n → α) → β) :=
  use f

-- Passing the consumer here keeps array construction outside its lookups.
private def cacheArgs {n : Nat} {α β : Type} (f : Fin n → α) (use : (Fin n → α) → β) :=
  let a := Array.ofFn f
  use fun j => a[j.val]'(by simp [a])

@[csimp] private theorem shareArgs_eq : @shareArgs = @cacheArgs := by
  funext n α β f use
  simp [shareArgs,cacheArgs]

/-- Compute the temporary layout and the continuation that uses it in
one fold. Each child supplies both parts. In particular, the result of a
call follows all its arguments, and the arms of a decision use disjoint
ranges while sharing a single result slot. -/
private def layout {globals} {ctx : ScopedDraft globals} {I : Type v} {d : ScalarDecl}
    {x : I → d.Value} {e} (proof : ComputesScalar ctx d x e) :
    List FrameDecl × (Nat → (expr → statement) → statement) :=
  match proof with
  | @ComputesScalar.scalar _ _ _ _d _ a => ([],fun _ use => use (lowerScalarExpr a.term))
  | @ComputesScalar.call _ _ _ _ _ _ _ _ _ _ _ _ j _ _ ref _ =>
    ([.temp (.integer (.fixed j))],fun start use => CFunc.Body.invokeThen (intType j) ref.toNat start use)
  | @ComputesScalar.stored _ _ _ _ _ _ j _ _ _ _ _ ref =>
    ([.temp j],fun start use => CFunc.Body.invokeThen (scalarExprType j) ref.toNat start use)
  | @ComputesScalar.apply _ _ _ _ _ decl ks r _ _ _ _ _ args _ _ _ ref =>
    shareArgs (fun j => (args j).layout) fun children =>
    let frames := (List.ofFn fun j => (children j).1).flatten
    (frames ++ [.temp r], fun start use =>
      consumeMany ks.length (fun j => (children j).2) (fun j => (children j).1.length) start fun values =>
        CFunc.Body.invokeThen (scalarExprType r) ref.toNat
          (start + frames.length) use (ks.map fun k => scalarExprType (decl k)) values)
  | .fromFloat dst a _ | @ComputesScalar.convert _ _ _ _ _ _ dst a =>
    let arg := a.layout
    (arg.1,fun start use => arg.2 start fun value => use (intCastCode dst value))
  | .toFloat dst a | .floatCast dst a =>
    let arg := a.layout
    (arg.1,fun start use => arg.2 start fun value => use (floatCastCode dst value))
  | @ComputesScalar.floatNeg _ _ _ fmt _ _ a =>
    let arg := a.layout
    (arg.1,fun start use => arg.2 start fun value => use (floatNegCode fmt value))
  | .floatNot a =>
    let arg := a.layout
    (arg.1,fun start use => arg.2 start fun value => use (floatNotCode value))
  | @ComputesScalar.unary _ _ _ j _ _ _ op _ a _ =>
    let arg := a.layout
    (arg.1,fun start use => arg.2 start fun value => use (intUnaryCode op j value))
  | @ComputesScalar.binary _ _ _ _ _ d _ _ _ _ _ op l r _ =>
    let a := l.layout
    let b := r.layout
    (a.1 ++ b.1,consumeBoth a.2 b.2 a.1.length op.node)
  | @ComputesScalar.floatBinary _ _ _ _ d _ _ _ _ op l r =>
    let a := l.layout
    let b := r.layout
    (a.1 ++ b.1,consumeBoth a.2 b.2 a.1.length (floatBinaryCode op))
  | @ComputesScalar.tern _ _ _ _ j _ _ _ _ _ _ g t f _ =>
    let guard := g.layout
    let yes := t.layout
    let no := f.layout
    (.temp (.integer (.fixed j)) :: (guard.1 ++ yes.1 ++ no.1),fun start use =>
      let first := start + 1 + guard.1.length
      let save := statement.Sset (tempId start)
      let body := guard.2 (start + 1) (Control.choose
        (yes.2 first save) (no.2 (first + yes.1.length) save))
      joinValue start j body use)
  | .land l r =>
    let a := l.layout
    let b := r.layout
    (.temp (.integer (.fixed .s32)) :: (a.1 ++ b.1),fun start use =>
      let save := statement.Sset (tempId start)
      let rhs := b.2 (start + 1 + a.1.length)
      joinValue start .s32 (a.2 (start + 1) (Control.andCode rhs save)) use)
  | .lor l r =>
    let a := l.layout
    let b := r.layout
    (.temp (.integer (.fixed .s32)) :: (a.1 ++ b.1),fun start use =>
      let save := statement.Sset (tempId start)
      let rhs := b.2 (start + 1 + a.1.length)
      joinValue start .s32 (a.2 (start + 1) (Control.orCode rhs save)) use)

/-- One temporary per syntactic invocation and one per decision. -/
def slots (proof : ComputesScalar ctx d x e) : List FrameDecl := proof.layout.1

private def consume (proof : ComputesScalar ctx d x e) (start : Nat) (use : expr → statement) :=
  proof.layout.2 start use

private theorem argument_lengths {n : Nat} (temps : Fin n → List FrameDecl)
    (calls : Fin n → List CallSite) (tests : Fin n → Nat)
    (each : ∀ i, (temps i).length = (calls i).length + tests i) :
    (List.ofFn temps).flatten.length = (List.ofFn calls).flatten.length + (List.ofFn tests).sum := by
  induction n with
  | zero => rfl
  | succ n ih =>
    have tail := ih (fun i => temps i.succ) (fun i => calls i.succ) (fun i => tests i.succ)
      (fun i => each i.succ)
    simp only [List.ofFn_succ,List.flatten_cons,List.length_append,List.sum_cons,each,tail]
    omega

theorem slots_length (proof : ComputesScalar ctx d x e) :
    proof.slots.length = (exprCalls e).length + proof.decisions := by
  induction proof with
  | scalar a => erw [a.term.no_calls]; rfl
  | call | stored => rfl
  | @apply _ _ _ _ _ decl _ _ _ a _ _ _ args _ _ _ _ ih =>
    erw [slots,layout,shareArgs,decisions,List.length_append,List.length_singleton,exprCalls,List.length_cons,
      IntegerCall.parameterTerms_map (decl := decl) a (fun t => exprCalls t),
      argument_lengths (fun j => (args j).slots) (fun j => exprCalls (a j))
        (fun j => (args j).decisions) ih]
    omega
  | toFloat _ _ ih | fromFloat _ _ _ ih | floatCast _ _ ih | floatNeg _ ih | floatNot _ ih
  | convert _ _ ih => exact ih
  | unary op wide _ _ ih => erw [(unary_parts op wide _).1]; exact ih
  | floatBinary op _ _ l r =>
    erw [slots,layout,decisions,(float_parts op _ _).1,List.length_append,List.length_append,l,r]
    exact Nat.add_add_add_comm _ _ _ _
  | binary op _ _ _ l r =>
    erw [slots,layout,decisions,(binary_parts op _ _).1,List.length_append,List.length_append,l,r]
    exact Nat.add_add_add_comm _ _ _ _
  | tern _ _ _ _ g t f =>
    simp only [slots,layout,decisions,List.length_cons,List.length_append,exprCalls]
    erw [g,t,f]
    simp only [Nat.add_assoc]
    apply congrArg (Nat.add _)
    ac_rfl
  | land _ _ l r | lor _ _ l r =>
    simp only [slots,layout,decisions,List.length_cons,List.length_append,exprCalls]
    erw [l,r]
    ac_rfl

theorem slots_calls (proof : ComputesScalar ctx d x e) (straight : proof.decisions = 0 := by rfl) :
    proof.slots.length = (exprCalls e).length := by
  rw [slots_length,straight,Nat.add_zero]

def steps {globals} {ctx : ScopedDraft globals} {I : Type v} {d : ScalarDecl} {x : I → d.Value} {e} (proof : ComputesScalar ctx d x e) : Nat :=
  match proof with
  | @ComputesScalar.scalar _ _ _ _d _ _ => 0
  | @ComputesScalar.call _ _ _ _ _ _ body n _ _ _ _ _kind _ _ _ _ => body.tests + (2 + 6*n) + 4
  | @ComputesScalar.stored _ _ _ _ _ _ _d _ _ callee _ _ _ => callee.steps + 2 + 4
  | @ComputesScalar.apply _ _ _ _ _ _ _ _d _ _ _ _ _ args _ _ _ _ => (List.ofFn fun j => (args j).steps).sum + (2 + 4)
  | .toFloat _ a | .fromFloat _ a _ | .floatCast _ a | @ComputesScalar.floatNeg _ _ _ _fmt _ _ a | .floatNot a
  | @ComputesScalar.convert _ _ _ _ _ _ _kind a | @ComputesScalar.unary _ _ _ _k _ _ _ _op _ a _ => a.steps
  | @ComputesScalar.binary _ _ _ _ _ _dst _ _ _ _ _ _ a b _
  | @ComputesScalar.floatBinary _ _ _ _ _dst _ _ _ _ _ a b => a.steps + b.steps
  | @ComputesScalar.tern _ _ _ _ _k _ _ _ _ _ _ g t f _ => g.steps + (max t.steps f.steps + 1) + 3
  | .land l r | .lor l r => l.steps + (r.steps + 1 + 1) + 3

/-- Each scalar parameter is released before the next activation.
This counts fresh Clight bytes independently of the LeanC cell model. -/
def peak {globals} {ctx : ScopedDraft globals} {I : Type v} {d : ScalarDecl} {x : I → d.Value} {e}
    (proof : ComputesScalar ctx d x e) : Nat :=
  match proof with
  | @ComputesScalar.scalar _ _ _ _d _ _ | @ComputesScalar.call _ _ _ _ _ _ _ _ _ _ _ _ _kind _ _ _ _ => 0
  | @ComputesScalar.stored _ _ _ _ _ _ _d _ _ callee _ _ _ => callee.peak
  | @ComputesScalar.apply _ _ _ _ _ decl ks _kind _ _ _ _ _ args _ _ _ _ =>
    max ((List.ofFn fun j => (args j).peak).foldr Nat.max 0) (Parameters.frameSize decl ks)
  | .toFloat _ a | .fromFloat _ a _ | .floatCast _ a | @ComputesScalar.floatNeg _ _ _ _fmt _ _ a | .floatNot a
  | @ComputesScalar.convert _ _ _ _ _ _ _kind a | @ComputesScalar.unary _ _ _ _k _ _ _ _op _ a _ => a.peak
  | @ComputesScalar.binary _ _ _ _ _ _dst _ _ _ _ _ _ l r _
  | @ComputesScalar.floatBinary _ _ _ _ _dst _ _ _ _ _ l r | .land l r | .lor l r => max l.peak r.peak
  | @ComputesScalar.tern _ _ _ _ _k _ _ _ _ _ _ g t f _ => max g.peak (max t.peak f.peak)

def Prepared.fn {proof : ComputesScalar ctx d x e} (_ready : proof.Prepared) : function :=
  let pieces := proof.layout
  Main.returning (scalarExprType d) (Frame.temps pieces.1) (pieces.2 0 (fun a => .Sreturn (some a)))

private theorem Prepared.fn_eq {proof : ComputesScalar ctx d x e} (ready : proof.Prepared) :
    ready.fn = Main.returning (scalarExprType d) (Frame.temps proof.slots)
      (proof.consume 0 (fun a => .Sreturn (some a))) := rfl

theorem Prepared.signature {proof : ComputesScalar ctx d x e} (ready : proof.Prepared) :
    Clight.type_of_fundef (.Internal ready.fn) = .Tfunction [] (scalarExprType d) cc_default := rfl

def callId (site : CallSite) : ident := poolId 0 site.slot

/-- Clight dispatches a call after its argument. The declaration
inventory lists the parent first, so compare the two orders explicitly. -/
def dispatches {globals} {ctx : ScopedDraft globals} {I : Type v} {d : ScalarDecl} {x : I → d.Value} {e}
    (proof : ComputesScalar ctx d x e) : List ident :=
  match proof with
  | @ComputesScalar.scalar _ _ _ _d _ _ => []
  | @ComputesScalar.call _ _ _ _ _ _ _ _ _ _ _ _ _kind _ _ ref _
  | @ComputesScalar.stored _ _ _ _ _ _ _kind _ _ _ _ _ ref => [poolId 0 ref.toNat]
  | @ComputesScalar.apply _ _ _ _ _ _ _ _d _ _ _ _ _ args _ _ _ ref =>
    (List.ofFn fun j => (args j).dispatches).flatten ++ ([poolId 0 ref.toNat] : List ident)
  | .toFloat _ a | .fromFloat _ a _ | .floatCast _ a | @ComputesScalar.floatNeg _ _ _ _fmt _ _ a | .floatNot a
  | @ComputesScalar.convert _ _ _ _ _ _ _kind a | @ComputesScalar.unary _ _ _ _k _ _ _ _op _ a _ => a.dispatches
  | @ComputesScalar.binary _ _ _ _ _ _dst _ _ _ _ _ _ l r _
  | @ComputesScalar.floatBinary _ _ _ _ _dst _ _ _ _ _ l r | .land l r | .lor l r => l.dispatches ++ r.dispatches
  | @ComputesScalar.tern _ _ _ _ _k _ _ _ _ _ _ g t f _ => g.dispatches ++ t.dispatches ++ f.dispatches

private theorem argument_perm {n : Nat} (sites : Fin n → List ident) (calls : Fin n → List CallSite)
    (each : ∀ j, (sites j).Perm ((calls j).map callId)) :
    (List.ofFn sites).flatten.Perm ((List.ofFn calls).flatten.map callId) := by
  induction n with
  | zero => exact .refl _
  | succ n ih =>
    simp only [List.ofFn_succ,List.flatten_cons,List.map_append]
    exact (each 0).append (ih (fun j => sites j.succ) (fun j => calls j.succ) (fun j => each j.succ))

theorem dispatches_perm (proof : ComputesScalar ctx d x e) :
    proof.dispatches.Perm ((exprCalls e).map callId) := by
  induction proof with
  | scalar a => erw [a.term.no_calls]; exact .refl _
  | call | stored => exact .refl _
  | @apply _ _ _ _ _ decl _ _ _ a _ _ _ args _ _ _ ref ih =>
    rw [exprCalls,IntegerCall.parameterTerms_map (decl := decl) a (fun t => exprCalls t),dispatches]
    have perm := argument_perm (fun j => (args j).dispatches) (fun j => exprCalls (a j)) ih
    exact (perm.append_right _).trans List.perm_append_comm
  | toFloat _ _ ih | fromFloat _ _ _ ih | floatCast _ _ ih | floatNeg _ ih | floatNot _ ih
  | convert _ _ ih => exact ih
  | unary op wide _ _ ih => erw [(unary_parts op wide _).1]; exact ih
  | floatBinary op _ _ l r =>
    erw [(float_parts op _ _).1,List.map_append]; exact l.append r
  | binary op _ _ _ l r =>
    erw [(binary_parts op _ _).1,List.map_append]; exact l.append r
  | tern _ _ _ _ g t f =>
    simp only [exprCalls,List.map_append]; exact (g.append t).append f
  | land _ _ l r | lor _ _ l r =>
    simp only [exprCalls,List.map_append]; exact l.append r

private theorem consumeMany_calls {n : Nat} (emit : Fin n → Nat → (expr → statement) → statement)
    (width : Fin n → Nat) (sites : Fin n → List ident)
    (each : ∀ j start use tail, (∀ v, directCalls (use v) = some tail) →
      directCalls (emit j start use) = some (sites j ++ tail))
    (start : Nat) (use : List expr → statement) (tail : List ident)
    (rest : ∀ vs, directCalls (use vs) = some tail) :
    directCalls (consumeMany n emit width start use) = some ((List.ofFn sites).flatten ++ tail) := by
  induction n generalizing start use with
  | zero => exact rest _
  | succ n ih =>
    rw [consumeMany,List.ofFn_succ,List.flatten_cons,List.append_assoc]
    apply each
    intro v
    exact ih (fun j => emit j.succ) (fun j => width j.succ) (fun j => sites j.succ)
      (fun j => each j.succ) _ (fun vs => use (v::vs)) (fun _ => rest _)

private theorem consume_calls (proof : ComputesScalar ctx d x e) (start : Nat)
    (use : expr → statement) (tail : List ident) (rest : ∀ v, directCalls (use v) = some tail) :
    directCalls (proof.consume start use) =
      some (proof.dispatches ++ tail) := by
  induction proof generalizing start use tail with
  | scalar a => exact rest _
  | call | stored =>
    simp only [consume,layout,CFunc.Body.invokeThen,directCalls,rest]
    rfl
  | apply args _ _ _ ref ih =>
    rw [consume,layout,shareArgs,dispatches,List.append_assoc]
    refine consumeMany_calls _ _ _ ih _ _ _ ?_
    intro _
    rw [CFunc.Body.invokeThen,directCalls,rest]
    rfl
  | toFloat _ _ ih | fromFloat _ _ _ ih | floatCast _ _ ih | floatNeg _ ih | floatNot _ ih
  | convert _ _ ih => exact ih start _ tail (fun _ => rest _)
  | unary op wide _ _ ih =>
    exact ih start _ tail (fun _ => rest _)
  | binary op _ _ _ l r | floatBinary op _ _ l r =>
    rw [dispatches,List.append_assoc]
    simp only [consume,layout,consumeBoth]
    apply l
    intro _
    exact r _ _ tail (fun _ => rest _)
  | tern _ _ _ _ g t f =>
    rw [dispatches]
    simp only [consume,layout,joinValue]
    refine calls_seq ?_ (rest _)
    rw [List.append_assoc]
    apply g
    intro v
    unfold consume at t f
    refine calls_choose ?_ ?_ v
    · rw [t _ _ [] (fun _ => rfl),List.append_nil]
    · rw [f _ _ [] (fun _ => rfl),List.append_nil]
  | land _ _ l r | lor _ _ l r =>
    rw [dispatches]
    simp only [consume,layout,joinValue]
    refine calls_seq ?_ (rest _)
    apply l
    intro v
    unfold consume at r
    first
    | rw [Control.andCode,Control.choose,directCalls,r _ _ [] (fun _ => rfl)]
    | rw [Control.orCode,Control.choose,directCalls,r _ _ [] (fun _ => rfl)]
    simp only [directCalls,List.append_nil,List.nil_append]

/-- Every occurrence in the source becomes one direct call in this frame.
A later operand is never copied into the branches of an earlier one. -/
theorem Prepared.call_sites {proof : ComputesScalar ctx d x e} (ready : proof.Prepared) :
    directCalls ready.fn.fn_body = some proof.dispatches := by
  have eq := proof.consume_calls 0 (fun a => .Sreturn (some a)) [] (fun _ => rfl)
  rw [List.append_nil] at eq
  exact eq

/-- When no call occurs inside an argument, the source inventory is
already in dispatch order. In particular this preserves the direct-call
ordering theorem for all the earlier parameterless programs. -/
theorem dispatches_eq (proof : ComputesScalar ctx d x e) (flat : exprNested e = []) :
    proof.dispatches = (exprCalls e).map callId := by
  induction proof with
  | scalar a => erw [a.term.no_calls]; rfl
  | call | stored => rfl
  | @apply _ _ _ _ _ decl _ _ _ a _ _ _ args _ _ _ _ _ =>
    rw [exprNested,IntegerCall.parameterTerms_map (decl := decl) a (fun t => exprCalls t),List.map_eq_nil_iff] at flat
    have size := (argument_perm (fun j => (args j).dispatches) (fun j => exprCalls (a j))
      (fun j => (args j).dispatches_perm)).length_eq
    rw [flat] at size
    rw [dispatches,List.length_eq_zero_iff.mp size,exprCalls,
      IntegerCall.parameterTerms_map (decl := decl) a (fun t => exprCalls t),flat]
    rfl
  | toFloat _ _ ih | fromFloat _ _ _ ih | floatCast _ _ ih | floatNeg _ ih | floatNot _ ih
  | convert _ _ ih => exact ih flat
  | unary op wide _ _ ih =>
    erw [(unary_parts op wide _).2.1] at flat
    erw [(unary_parts op wide _).1]
    exact ih flat
  | floatBinary op _ _ left right =>
    erw [(float_parts op _ _).2.1,List.append_eq_nil_iff] at flat
    erw [dispatches,(float_parts op _ _).1,List.map_append,left flat.1,right flat.2]
    rfl
  | binary op _ _ _ left right =>
    erw [(binary_parts op _ _).2.1,List.append_eq_nil_iff] at flat
    erw [dispatches,(binary_parts op _ _).1,List.map_append,left flat.1,right flat.2]
    rfl
  | tern _ _ _ _ g t f =>
    simp only [exprNested,List.append_eq_nil_iff] at flat
    simp only [dispatches,exprCalls,List.map_append,g flat.1.1,t flat.1.2,f flat.2]
    rfl
  | land _ _ l r | lor _ _ l r =>
    simp only [exprNested,List.append_eq_nil_iff] at flat
    simp only [dispatches,exprCalls,List.map_append,l flat.1,r flat.2]
    rfl

theorem Prepared.call_inventory {proof : ComputesScalar ctx d x e} (ready : proof.Prepared) :
    ∃ ids, directCalls ready.fn.fn_body = some ids ∧
      ids.Perm ((exprCalls e).map callId) ∧ (exprNested e = [] → ids = (exprCalls e).map callId) :=
  ⟨_,ready.call_sites,proof.dispatches_perm,proof.dispatches_eq⟩

/-- A single call has exactly the existing direct return implementation.
The index of the declaration determines the Clight result type. -/
theorem direct {α : Type} [IsCType α] {term : CExpr DraftCtx α} {body : CFunc.Body.{v} [] term}
    {n dt dm} {cost : SourceCosts} (path : body.Chain n dt dm (@cost))
    (kind : body.decl = .integer (.fixed k)) (input : I → body.inputs)
    (ref : CVarRef (ScopedDraft globals) (CFunctionType (CVarScope.nil : CVarScope ([] : List Type))
      false (IntegerDecl.fixed k).type)) (accounted)
    (ready : (call (ctx := ctx) path kind input ref accounted).Prepared) :
    ready.fn = body.callerFunction ref.toNat := by
  change Main.returning (intType k) [(tempId 0,intType k)]
    (CFunc.Body.invokeThen (intType k) ref.toNat 0 (fun a => .Sreturn (some a))) = _
  unfold CFunc.Body.callerFunction
  rw [kind]
  rfl

def Links (proof : ComputesScalar ctx d x e) (ge : genv) : Prop := by
  induction proof with
  | scalar => exact True
  | @call _ _ _ _ _ _ body _ _ _ _ path _ _ _ ref _ =>
    exact Resolves ge empty_env (poolId 0 ref.toNat) (.Internal path.fn) []
      (scalarExprType body.decl) ∧ path.Links ge
  | @stored _ _ _ _ _ _ j _ _ callee _ _ ref ih =>
    exact ∃ ready : callee.Prepared,
      Resolves ge empty_env (poolId 0 ref.toNat) (.Internal ready.fn) [] (scalarExprType j) ∧ ih
  | @apply _ _ _ _ _ decl ks r _ _ _ _ _ _ callee _ _ ref ih =>
    exact (∀ j, ih j) ∧ Resolves ge empty_env (poolId 0 ref.toNat)
      (.Internal callee.fn) (ks.map fun k => scalarExprType (decl k)) (scalarExprType r)
  | toFloat _ _ ih | fromFloat _ _ _ ih | floatCast _ _ ih | floatNeg _ ih | floatNot _ ih
  | convert _ _ ih | unary _ _ _ _ ih => exact ih
  | binary _ _ _ _ l r | floatBinary _ _ _ l r | land _ _ l r | lor _ _ l r => exact l ∧ r
  | tern _ _ _ _ g t f => exact g ∧ t ∧ f

/-- A bound for the actual Clight execution. A returned frame can advance
the block frontier. Every old block retains its permissions and contents
and no new byte remains accessible. Zero peak retains the stronger pure
history guarantee for expressions without parameter frames. -/
def effects (n bytes : Nat) : Evidence := fun _ s xs last =>
  events xs = E0 ∧ Budget s xs last n bytes 0 ∧
  Mem.unchanged_on (fun b _ => Mem.valid_block (memoryOf s) b) (memoryOf s) (memoryOf last) ∧
  (bytes = 0 → memoryOf last = memoryOf s ∧ ∀ x ∈ xs, memoryOf x.2 = memoryOf s)

def Run (xi : ExternalCalls) (ge : genv) (n bytes : Nat) (s t : state) : Prop :=
  Total xi ge s fun xs last => last = t ∧ effects n bytes 0 s xs last

namespace Run
variable {xi : ExternalCalls} {ge : genv} {n p l q : Nat} {s t u : state}

theorem ofSilent (run : Silent xi ge n s t) : Run xi ge n 0 s t := by
  have same : memoryOf t = memoryOf s := by
    induction run with
    | done => rfl
    | next _ eq _ ih => exact ih.trans eq
  apply (pure_steps run).weaken
  intro xs last pure
  have eq := (congrArg memoryOf pure.result).trans same
  refine ⟨pure.result,pure.silent,pure.budget,?_,fun _ => ⟨eq,pure.unchanged⟩⟩
  rw [eq]
  exact Mem.unchanged_on_refl _ _

theorem relax (run : Run xi ge n p s t) (time : n ≤ l) (space : p ≤ q) :
    Run xi ge l q s t := by
  apply Total.weaken run
  rintro xs last ⟨eq,quiet,budget,old,zero⟩
  exact ⟨eq,quiet,budget.relax time space (Nat.le_refl _),old,fun h => zero (by omega)⟩

theorem join (first : Run xi ge n p s t) (second : Run xi ge l q t u) :
    Run xi ge (n+l) (max p q) s u := by
  apply Total.thenDo first
  rintro xs _ ⟨rfl,quiet,one,same,zero⟩
  apply Total.weaken second
  rintro ys last ⟨eq,quiet',two,same',zero'⟩
  refine ⟨eq,by rw [events_append,quiet,quiet']; rfl,?_,?_,?_⟩
  · simpa only [Nat.zero_add] using one.seq two
  · apply Mem.unchanged_on_trans _ _ _ _ same
    exact Mem.unchanged_on_implies _ _ _ _ same' fun _ _ valid _ =>
      Mem.valid_block_unchanged_on _ _ _ _ same valid
  · intro none
    obtain ⟨mid,pre⟩ := zero (by omega)
    obtain ⟨endEq,post⟩ := zero' (by omega)
    refine ⟨endEq.trans mid,fun x hx => ?_⟩
    exact (List.mem_append.mp hx).elim (pre x) fun h => (post x h).trans mid

theorem next (step : ∀ tr last, step1 xi ge s tr last ↔ tr = E0 ∧ last = t)
    (same : memoryOf t = memoryOf s) (rest : Run xi ge n p t u) :
    Run xi ge (n+1) p s u := by
  have start : Silent xi ge 1 s t := .next step same (.done _)
  exact ((ofSilent start).join rest).relax (by omega) (by omega)

theorem finish (run : Run xi ge n p s t)
    (step : ∀ tr last, step1 xi ge t tr last ↔ tr = E0 ∧ last = u)
    (same : memoryOf u = memoryOf t) : Run xi ge (n+1) p s u := by
  have stop : Silent xi ge 1 t u := .next step same (.done _)
  exact (run.join (ofSilent stop)).relax (Nat.le_refl _) (by omega)

/-- Execute the same call node for a returned computation or a parameter
frame. The continuation resumes in the memory produced by the callee. -/
theorem invoke {slot : Nat} {ty : Ctypes.type} {types : List Ctypes.type}
    {callee : function} {args : List expr} {values : List val} {v : val}
    {le : temp_env} {m after : mem}
    (resolved : Resolves ge empty_env (poolId 0 slot) (.Internal callee) types ty)
    (actuals : ExactArgs ge empty_env le m args types values)
    (fn : function) (k : cont) (dst : Nat) (ret : statement)
    (body : let saved := cont.Kcall (some (tempId dst)) fn empty_env le (.Kseq ret k)
      Run xi ge n p (.Callstate (.Internal callee) values saved m) (.Returnstate v saved after)) :
    Run xi ge (n+4) p (.State fn (.Ssequence (CFunc.Body.invokeStatement ty slot dst types args) ret)
      k empty_env le m) (.State fn ret k empty_env (PTree.set (tempId dst) v le) after) := by
  refine .next (Main.begin_sequence xi ge fn _ _ _ _ _ _) rfl
    (.next (resolved_entry resolved actuals xi fn (.Kseq ret k) (some (tempId dst))) rfl ?_)
  exact (body.finish (CFunc.Body.resumeCall xi ge fn le dst ret k v after) rfl).finish
    (Main.resume_sequence xi ge fn ret k _ _ _) rfl

open IntegerCall Parameters in
theorem frame {J : Type v} {K : Type} {decl : K → ScalarDecl} {ks : List K}
    {vs : J → (j : Fin ks.length) → (decl (ks.get j)).Input} {r : ScalarDecl}
    {y : J → r.Value} {term} (callee : PreparedReturn decl ks vs r y term)
    (i : J) (xi : ExternalCalls) (ge : genv) (m : mem) :
    ∃ v after, ScalarResult r (r.observe (y i)) v ∧ ∀ saved, call_cont saved = saved →
      Run xi ge 2 (frameSize decl ks)
        (.Callstate (.Internal callee.fn) (actuals (frameBindings decl (vs i) 0)) saved m)
        (.Returnstate v saved after) := by
  obtain ⟨v,after,obs,kept,run⟩ := callee.returns i xi ge m
  cases ks with
  | nil =>
    refine ⟨v,m,obs,fun saved contEq => ?_⟩
    have empty {us : J → ParamValues []} {budget : DraftCtx} (b : ScalarBodyFor [] r us y)
        (ready : b.Prepared budget.forReturn) :
        Run xi ge 2 0 (.Callstate (.Internal (deliverScalar b ready).val) [] saved m)
          (.Returnstate v saved m) := by
      obtain ⟨n,bound,w,seen,steps⟩ := (CFunc.Body.scalar ready).closedReturns i xi ge saved m
      have eq : n = 0 := Nat.eq_zero_of_le_zero bound
      subst n
      have same : w = v := (scalar_stored (d := r) (x := y i) seen).trans (scalar_stored obs).symm
      rw [CFunc.Body.closedScalar b ready,contEq,same] at steps
      exact .ofSilent steps
    cases callee with
    | integer b h => exact empty b h
    | @scalar _ _ vs _ _ _ b h =>
      have same : vs = (fun _ j => Fin.elim0 j) := funext fun _ => funext fun j => Fin.elim0 j
      subst vs
      exact empty (us := fun _ j => Fin.elim0 j) b h
  | cons j ks =>
    refine ⟨v,after,obs,fun saved contEq => ?_⟩
    apply Total.weaken (run saved contEq)
    rintro xs _ ⟨⟨w,last,rfl,quiet,rfl,rfl⟩,cost⟩
    refine ⟨rfl,quiet,standard_iff.mp cost,kept,?_⟩
    intro zero
    have positive := Heap.stride_pos (decl j)
    change Heap.stride (decl j) + frameSize decl ks = 0 at zero
    omega

end Run

/-- Later operands can only change temporary slots at or above start. -/
private def Keeps (start : Nat) (le after : temp_env) : Prop :=
  ∀ j, j < start → PTree.get (tempId j) after = PTree.get (tempId j) le

private theorem savedValue (start : Nat) (le : temp_env) (v : val) (ty : Ctypes.type) :
    let after := PTree.set (tempId start) v le
    Keeps start le after ∧ ∀ {ge e last m}, Keeps (start+1) after last →
      ExactValue ge e last m (.Etempvar (tempId start) ty) v := by
  refine ⟨fun _ before => PTree.gso _ _ (fun eq => (Nat.ne_of_lt before) (tempId_injective eq)),?_⟩
  intro ge e last m keep
  exact temp_exact ty ((keep start (Nat.lt_succ_self _)).trans (PTree.gss _ _ _))

/-- The observed result of a returned scalar remains available in
its temporary across later operand evaluations, including float payloads. -/
private theorem savedScalar {d : ScalarDecl} {x : d.Value} {v : val}
    (obs : ScalarResult d (d.observe x) v) (start : Nat) (le : temp_env) :
    let ty := scalarExprType d
    let after := PTree.set (tempId start) v le
    Keeps start le after ∧ ScalarRunIn (fun _ _ last _ => Keeps (start+1) after last)
      (.Etempvar (tempId start) ty) d (d.observe x) := by
  obtain ⟨kept,read⟩ := savedValue start le v (scalarExprType d)
  refine ⟨kept,?_⟩
  cases d with
  | integer k =>
    obtain ⟨fit,rfl,_⟩ := obs
    exact ⟨fit,read⟩
  | floating fmt =>
    obtain ⟨bits,rep,observed⟩ := obs
    obtain rfl := observe_float.mp observed
    exact ⟨bits,rep,read⟩

private theorem callValue {d : ScalarDecl} {s : d.Value} {v : val}
    (kind : d = .integer (.fixed k)) (obs : ScalarResult d (d.observe s) v) :
    let z : Int := _root_.cast (congrArg ScalarDecl.Value kind) s
    InRange k z ∧ v = intValue k z := by
  subst d
  exact ⟨obs.1,obs.2.1⟩

/-- Evaluating the operands leaves an exact Clight expression. Its value
survives all later calls whose temporaries begin after these slots. -/
private def Evaluated (proof : ComputesScalar ctx d x e) {ge : genv}
    (i : I) (xi : ExternalCalls) (caller : function) (c : cont) (m : mem)
    (le : temp_env) (start : Nat) (use : expr → statement) : Prop :=
    ∃ a after final,
      Run xi ge proof.steps proof.peak (.State caller (proof.consume start use) c empty_env le m)
        (.State caller (use a) c empty_env after final) ∧
      Keeps start le after ∧ typeof a = scalarExprType d ∧
      ScalarRunIn (fun _ _ last _ => Keeps (start + proof.slots.length) after last)
        a d (d.observe (x i))

open IntegerCall Parameters in
/-- Once the last operand finishes, the entire list still evaluates to
the values required by the stored body, in parameter order. -/
private theorem evalMany {K : Type} {decl : K → ScalarDecl} {ks : List K}
    {xs : I → (j : Fin ks.length) → (decl (ks.get j)).Value}
    {a : (j : Fin ks.length) → CExpr (ScopedDraft globals) (decl (ks.get j)).type}
    (args : (j : Fin ks.length) → ComputesScalar ctx (decl (ks.get j)) (fun i => xs i j) (a j))
    {ge : genv} (i : I) (xi : ExternalCalls) (caller : function) (c : cont)
    (each : ∀ j m le start use, (args j).Evaluated (ge := ge) i xi caller c m le start use)
    (m : mem) (le : temp_env) (start offset : Nat) (use : List expr → statement) :
    ∃ values after final,
      Run xi ge (List.ofFn fun j => (args j).steps).sum ((List.ofFn fun j => (args j).peak).foldr Nat.max 0)
        (.State caller (consumeMany ks.length (fun j => (args j).consume)
          (fun j => (args j).slots.length) start use) c empty_env le m)
        (.State caller (use values) c empty_env after final) ∧
      Keeps start le after ∧ ∀ last memory,
        Keeps (start + (List.ofFn fun j => (args j).slots).flatten.length) after last →
        ExactArgs ge empty_env last memory values (ks.map fun k => scalarExprType (decl k))
          (actuals (frameBindings decl (ks := ks) (fun j => (decl (ks.get j)).asInput (xs i j)) offset)) := by
  induction ks generalizing m le start offset use with
  | nil => exact ⟨[],le,m,.ofSilent (.done _),fun _ _ => rfl,fun _ _ _ => .nil⟩
  | cons j ks ih =>
    let next := start + (args 0).slots.length
    obtain ⟨v,mid,m',head,old,ty,observed⟩ := each 0 m le start (fun v =>
      consumeMany ks.length (fun l => (args l.succ).consume) (fun l => (args l.succ).slots.length)
        next (fun vs => use (v :: vs)))
    obtain ⟨vs,after,final,tail,saved,reads⟩ := ih (xs := fun i l => xs i l.succ)
      (a := fun l => a l.succ) (fun l => args l.succ) (fun l => each l.succ)
      m' mid next (offset+1) (fun vs => use (v :: vs))
    refine ⟨v :: vs,after,final,?_,?_,?_⟩
    · simp only [List.length_cons,List.ofFn_succ,List.sum_cons,List.foldr_cons]
      exact head.join tail
    · exact fun p lt => (saved p (Nat.lt_of_lt_of_le lt (Nat.le_add_right _ _))).trans (old p lt)
    · intro last memory keep
      simp only [List.length_cons,List.ofFn_succ,List.flatten_cons,List.length_append,← Nat.add_assoc] at keep
      have kept : Keeps next mid last := fun p lt =>
        (keep p (Nat.lt_of_lt_of_le lt (Nat.le_add_right _ _))).trans (saved p lt)
      obtain ⟨z,rep,read⟩ := observed.observed
      refine ExactArgs.cons (read (ge := ge) (e := empty_env) (m := memory) kept) ?_ (reads last memory keep)
      have cast := return_cast (x := xs i 0) ty rep memory
      exact cast.trans (congrArg some ((scalar_stored (x := xs i 0) rep).trans
        (Binding.argument_datum (tempId offset) (decl j) (xs i 0)).symm))

/-- The decision consumes a value immediately. Inside either arm, all
temporaries below `first` still have their values from before the test. -/
private def Reaches (ge : genv) (xi : ExternalCalls) (caller : function) (c : cont) (m : mem)
    (le : temp_env) (first bound bytes : Nat) (code : statement) (use : expr → statement)
    (j : IntKind) (z : Int) : Prop :=
  ∃ a after final,
    Run xi ge bound bytes (.State caller code c empty_env le m) (.State caller (use a) c empty_env after final) ∧
    Keeps first le after ∧ typeof a = intType j ∧ InRange j z ∧
    ExactValue ge empty_env after final a (intValue j z)

section
variable {ge : genv} {xi : ExternalCalls} {caller : function} {c : cont} {m : mem}
    {le : temp_env} {first bound start bytes : Nat} {use : expr → statement} {j : IntKind} {z : Int}
    {y : I → Int} {t : CExpr (ScopedDraft globals) (IntegerDecl.fixed k).type}
    {proof : ComputesInt ctx k y t} {i : I}

private theorem Evaluated.immediate
    (value : proof.Evaluated (ge := ge) i xi caller c m le start use)
    (before : first ≤ start := by exact Nat.le_refl _) (cap : proof.steps ≤ bound := by exact Nat.le_refl _)
    (space : proof.peak ≤ bytes := by exact Nat.le_refl _) :
    Reaches ge xi caller c m le first bound bytes (proof.consume start use) use k (y i) := by
  obtain ⟨a,after,final,run,kept,ty,range,read⟩ := value
  exact ⟨a,after,final,run.relax cap space,fun p lt => kept p (Nat.lt_of_lt_of_le lt before),
    ty,range,read (ge := ge) (e := empty_env) (le := after) (m := final) (fun _ _ => rfl)⟩

private theorem Reaches.choose {code yes no : statement} {tests peak : Nat} {g : IntKind} {v : Int}
    (test : Reaches ge xi caller c m le first tests peak code (Control.choose yes no) g v)
    (arm : ∀ mid next, Reaches ge xi caller c next mid first bound bytes (if v ≠ 0 then yes else no) use j z) :
    Reaches ge xi caller c m le first (tests + (bound + 1)) (max peak bytes) code use j z := by
  obtain ⟨a,mid,next,run,kept,ty,range,read⟩ := test
  obtain ⟨b,after,final,branch,saved,ty',range',value⟩ := arm mid next
  exact ⟨b,after,final,
    run.join (.next (read.step_if ty range xi caller yes no c) rfl branch),
    fun i lt => (saved i lt).trans (kept i lt),ty',range',value⟩

private theorem Reaches.bool (fit : InRange .s32 z) :
    Reaches ge xi caller c m le first bound bytes (use (Control.num z)) use .s32 z :=
  ⟨_,le,m,(Run.ofSilent (.done _)).relax (Nat.zero_le _) (Nat.zero_le _),fun _ _ => rfl,rfl,fit,literal_exact _ _⟩

private theorem Reaches.normalized {code : statement}
    (right : Reaches ge xi caller c m le first bound bytes code (Control.normalize use) j z) :
    Reaches ge xi caller c m le first (bound+1) bytes code use .s32 (if z ≠ 0 then 1 else 0) := by
  rw [show bytes = max bytes 0 from (Nat.max_zero _).symm]
  apply Reaches.choose (bound := 0) (yes := use (Control.num 1)) (no := use (Control.num 0)) right
  intro mid next
  by_cases nz : z ≠ 0
  · rw [ite_eq_left nz,ite_eq_left nz]
    exact .bool (by decide)
  · rw [ite_eq_right nz,ite_eq_right nz]
    exact .bool (by decide)

/-- The chosen arm reaches one assignment. Only its result occupies the
reserved slot. The statement that uses it appears once after the sequence. -/
private theorem merge {code : statement}
    (shape : proof.consume start use = .Ssequence code (use (.Etempvar (tempId start) (intType k))))
    (cost : proof.steps = bound + 3) (space : proof.peak = bytes) (fresh : 0 < proof.slots.length)
    (selected : Reaches ge xi caller (.Kseq (use (.Etempvar (tempId start) (intType k))) c)
      m le (start+1) bound bytes code (.Sset (tempId start)) k (y i)) :
    proof.Evaluated (ge := ge) i xi caller c m le start use := by
  obtain ⟨a,after,final,run,kept,_,range,read⟩ := selected
  obtain ⟨saved,value⟩ := savedValue start after (intValue k (y i)) (intType k)
  unfold Evaluated
  rw [shape,cost,space]
  refine ⟨.Etempvar (tempId start) (intType k),_,final,.next (Main.begin_sequence xi ge caller _ _ _ _ _ _) rfl ?_,
    fun p lt => (saved p lt).trans (kept p (Nat.lt_succ_of_lt lt)),rfl,range,?_⟩
  · exact (run.finish (read.step_set xi caller _ _) rfl).finish
      (Main.resume_sequence xi ge caller _ c _ _ _) rfl
  · intro ge e last memory keep
    exact value fun p lt => keep p (Nat.lt_of_lt_of_le lt (Nat.add_le_add_left fresh _))

end

private theorem Prepared.finish {proof : ComputesScalar ctx d x e} (ready : proof.Prepared) {ge : genv}
    (i : I) (xi : ExternalCalls) (c : cont) (m : mem)
    (evaluation : proof.Evaluated (ge := ge) i xi ready.fn c m
      (create_undef_temps (Frame.temps proof.slots)) 0 (fun a => .Sreturn (some a))) :
    ∃ v final, ScalarResult d (d.observe (x i)) v ∧
      Run xi ge (proof.steps + 2) proof.peak (.Callstate (.Internal ready.fn) [] c m)
        (.Returnstate v (call_cont c) final) := by
  obtain ⟨a,after,final,run,_,ty,result⟩ := evaluation
  obtain ⟨v,obs,value⟩ := result.observed
  have cast : Cop.sem_cast v (typeof a) (scalarExprType d) final = some v := by
    rw [ty]
    exact CFunc.Body.resultCast obs final
  refine ⟨v,final,obs,.next (Main.enterReturning ge _ _ _ m xi) rfl ?_⟩
  exact run.finish (Main.return_value ready.fn
    (value (ge := ge) (e := empty_env) (le := after) (m := final) (fun _ _ => rfl)) cast xi) rfl

private theorem keepScalar {a : expr} {d : ScalarDecl} {v : d.Value} {s t : Nat} {before after : temp_env}
    (saved : Keeps s before after) (more : s ≤ t)
    (run : ScalarRunIn (fun _ _ last _ => Keeps s before last) a d (d.observe v)) :
    ScalarRunIn (fun _ _ last _ => Keeps t after last) a d (d.observe v) := by
  have prior {last} (h : Keeps t after last) : Keeps s before last :=
    fun j lt => (h j (Nat.lt_of_lt_of_le lt more)).trans (saved j lt)
  cases d with
  | integer k => exact ⟨run.1,fun h => run.2 (prior h)⟩
  | floating fmt =>
    obtain ⟨bits,obs,read⟩ := run
    exact ⟨bits,obs,fun h => read (prior h)⟩

/-- All strict scalar operations share the same evaluation order, temporary
discipline, trace and memory proof. The node law only sees two typed values. -/
private theorem evaluateBoth {ge : genv} {i : I} {xi : ExternalCalls} {caller : function}
    {c : cont} {m : mem} {le : temp_env} {start : Nat} {use : expr → statement}
    {j k : ScalarDecl} {y : I → j.Value} {z : I → k.Value} {a b}
    {whole : ComputesScalar ctx d x e}
    (left : ComputesScalar ctx j y a) (right : ComputesScalar ctx k z b) (node : expr → expr → expr)
    (code : whole.consume start use =
      consumeBoth left.consume right.consume left.slots.length node start use)
    (space : whole.slots = left.slots ++ right.slots)
    (time : whole.steps = left.steps + right.steps)
    (peak : whole.peak = max left.peak right.peak)
    (first : ∀ next, left.Evaluated (ge := ge) i xi caller c m le start next)
    (second : ∀ mem temps next, right.Evaluated (ge := ge) i xi caller c mem temps
      (start + left.slots.length) next)
    (law : ∀ {P u v}, typeof u = scalarExprType j → typeof v = scalarExprType k →
      ScalarRunIn P u j (j.observe (y i)) → ScalarRunIn P v k (k.observe (z i)) →
      typeof (node u v) = scalarExprType d ∧ ScalarRunIn P (node u v) d (d.observe (x i))) :
    whole.Evaluated (ge := ge) i xi caller c m le start use := by
  obtain ⟨u,mid,next,run₁,saved,tyU,readU⟩ :=
    first (fun u => right.consume (start + left.slots.length) fun v => use (node u v))
  obtain ⟨v,after,final,run₂,kept,tyV,readV⟩ :=
    second next mid (fun v => use (node u v))
  unfold Evaluated
  rw [code,space,time,peak,List.length_append,← Nat.add_assoc]
  refine ⟨node u v,after,final,run₁.join run₂,?_,law tyU tyV ?_ readV⟩
  · intro n lt
    exact (kept n (Nat.lt_of_lt_of_le lt (Nat.le_add_right _ _))).trans (saved n lt)
  · exact keepScalar kept (Nat.le_add_right _ _) readU

private theorem evaluate (proof : ComputesScalar ctx d x e) {ge : genv} (links : proof.Links ge)
    (i : I) (xi : ExternalCalls) (caller : function) (c : cont) (m : mem)
    (le : temp_env) (start : Nat) (use : expr → statement) :
    proof.Evaluated (ge := ge) i xi caller c m le start use := by
  induction proof generalizing caller c m le start use with
  | scalar a =>
    refine ⟨lowerScalarExpr a.term,le,m,.ofSilent (.done _),fun _ _ => rfl,lowerScalarExpr_type _,?_⟩
    exact scalar_expr_exact_with (slot := fun j k => .Etempvar (tempId j) (intType k))
      (fun _ _ => rfl) (fun _ _ _ _ found => by contradiction) (a.evaluates i)
  | @call _ _ _ _ _ _ body depth _ _ _ path j kind input ref _ =>
    let a := expr.Etempvar (tempId start) (intType j)
    obtain ⟨n,cap,v,obs,run⟩ := CFunc.Body.callThen (result := ScalarResult body.decl (body.decl.observe (body.value (input i))))
      (limit := body.tests) (slot := ref.toNat) (callee := path.fn)
      (steps := 2+6*depth) links.1 xi c m (fun saved => path.run links.2 (input i) xi saved m)
      caller le start (use a)
    obtain ⟨range,rfl⟩ := callValue kind obs
    rw [show scalarExprType body.decl = intType j by rw [kind]; rfl] at run
    obtain ⟨kept,read⟩ := savedValue start le (intValue j (body.intAt kind (input i))) (intType j)
    exact ⟨a,_,m,(Run.ofSilent run).relax
      (Nat.add_le_add_right (Nat.add_le_add_right cap _) _) (Nat.le_refl _),kept,rfl,range,read⟩
  | @stored _ _ _ _ _ _ j y _ callee _ input ref ih =>
    obtain ⟨ready,resolved,prior⟩ := links
    let a := expr.Etempvar (tempId start) (scalarExprType j)
    let saved := cont.Kcall (some (tempId start)) caller empty_env le (.Kseq (use a) c)
    obtain ⟨v,final,obs,run⟩ :=
      ready.finish (ge := ge) (input i) xi saved m (ih prior (input i) ready.fn saved m _ _ _)
    obtain ⟨kept,read⟩ := savedScalar obs start le
    exact ⟨a,_,final,Run.invoke resolved .nil caller c start (use a) run,kept,rfl,read⟩
  | @apply _ _ _ _ _ decl ks r xs a vs y _ args callee input actual ref ih =>
    let dst := start + (List.ofFn fun j => (args j).slots).flatten.length
    let result := expr.Etempvar (tempId dst) (scalarExprType r)
    let ret := use result
    obtain ⟨values,mid,next,first,saved,read⟩ := evalMany (decl := decl) (ks := ks) (xs := xs) (a := a) args i xi caller c
      (fun j => ih j (links.1 j) i caller c) m le start 0
      (fun values => CFunc.Body.invokeThen (scalarExprType r) ref.toNat dst use (ks.map fun k => scalarExprType (decl k)) values)
    have actuals := read mid next (fun _ _ => rfl)
    rw [← actual i] at actuals
    obtain ⟨v,final,obs,body⟩ := Run.frame callee (input i) xi ge next
    let k := cont.Kcall (some (tempId dst)) caller empty_env mid (.Kseq ret c)
    have call := Run.invoke links.2 actuals caller c dst ret (body k rfl)
    obtain ⟨kept,after⟩ := savedScalar obs dst mid
    refine ⟨result,_,final,first.join call,?_,rfl,?_⟩
    · exact fun p lt => (kept p (Nat.lt_of_lt_of_le lt (Nat.le_add_right _ _))).trans (saved p lt)
    · rw [slots,layout,shareArgs,List.length_append,List.length_singleton,← Nat.add_assoc]
      exact after
  | fromFloat dst arg defined ih =>
    obtain ⟨b,after,final,run,kept,ty,read⟩ :=
      ih links i caller c m le start (fun v => use (intCastCode dst v))
    exact ⟨_,_,_,run,kept,rfl,ScalarRunIn.toInteger dst ty read (defined i)⟩
  | toFloat dst arg ih =>
    obtain ⟨b,after,final,run,kept,ty,read⟩ :=
      ih links i caller c m le start (fun v => use (floatCastCode dst v))
    exact ⟨_,_,_,run,kept,rfl,ScalarRunIn.toFloat dst ty read⟩
  | floatCast dst arg ih =>
    obtain ⟨b,after,final,run,kept,ty,read⟩ :=
      ih links i caller c m le start (fun v => use (floatCastCode dst v))
    exact ⟨_,_,_,run,kept,rfl,ScalarRunIn.castFloat dst ty read⟩
  | @floatNeg _ _ _ fmt _ _ arg ih =>
    obtain ⟨b,after,final,run,kept,ty,read⟩ :=
      ih links i caller c m le start (fun v => use (floatNegCode fmt v))
    exact ⟨_,_,_,run,kept,rfl,ScalarRunIn.neg ty read⟩
  | floatNot arg ih =>
    obtain ⟨b,after,final,run,kept,ty,read⟩ :=
      ih links i caller c m le start (fun v => use (floatNotCode v))
    exact ⟨_,_,_,run,kept,rfl,ScalarRunIn.logicalNot ty read⟩
  | @convert _ _ _ j y a dst arg ih =>
    obtain ⟨b,after,final,run,kept,ty,range,read⟩ :=
      ih links i caller c m le start (fun v => use (intCastCode dst v))
    refine ⟨_,_,_,run,kept,rfl,convert_range _ _,fun {_ _ last memory} keep => cast_exact _ (read keep) ?_⟩
    rw [ty]
    exact int_cast j dst range memory
  | @unary _ _ _ j y z a op wide arg defined ih =>
    obtain ⟨b,after,final,run,kept,ty,range,read⟩ :=
      ih links i caller c m le start (fun v => use (intUnaryCode op j v))
    refine ⟨_,_,_,run,kept,rfl,unary_range (defined i),fun {_ _ last memory} keep => unary_exact _ (read keep) ?_⟩
    rw [ty]
    exact unary_int_correct memory op wide range (defined i)
  | @binary _ _ _ l r d y z out a b op left right defined ihL ihR =>
    refine evaluateBoth left right op.node rfl rfl rfl rfl
      (ihL links.1 i caller c m le start) (fun next mid => ihR links.2 i caller c next mid _) ?_
    intro P u v tyU tyV lhs rhs
    refine ⟨rfl,(op.correct lhs.1 rhs.1 (defined i) ge.genv_cenv m).1,?_⟩
    intro g env last memory init
    apply binary_exact _ (lhs.2 init) (rhs.2 init)
    rw [tyU,tyV]
    exact (op.correct lhs.1 rhs.1 (defined i) g.genv_cenv memory).2
  | floatBinary op left right ihL ihR =>
    refine evaluateBoth left right (floatBinaryCode op) rfl rfl rfl rfl
      (ihL links.1 i caller c m le start) (fun next mid => ihR links.2 i caller c next mid _) ?_
    intro P u v tyU tyV lhs rhs
    exact ⟨floatBinaryCode_type op _ _,ScalarRunIn.floatBinary op tyU tyV lhs rhs⟩
  | @tern _ _ _ _ _ x _ _ _ _ _ g t f _ guard yes no =>
    refine merge (bound := g.steps + (max t.steps f.steps + 1)) (bytes := max g.peak (max t.peak f.peak)) rfl rfl rfl (Nat.succ_pos _) ?_
    apply Reaches.choose (guard links.1 i caller _ m le (start+1) _).immediate
    intro mid next
    by_cases h : x i = 0
    · erw [ite_eq_right (show ¬ (x i ≠ 0) from fun nz => nz h),dite_eq_left h]
      exact (no links.2.2 ⟨i,h⟩ caller _ next mid _ _).immediate
        (Nat.le_trans (Nat.le_add_right _ _) (Nat.le_add_right _ _)) (Nat.le_max_right _ _) (Nat.le_max_right _ _)
    · erw [ite_eq_left h,dite_eq_right h]
      exact (yes links.2.1 ⟨i,h⟩ caller _ next mid _ _).immediate (Nat.le_add_right _ _) (Nat.le_max_left _ _) (Nat.le_max_left _ _)
  | @land _ _ _ _ x _ _ _ l r left right =>
    refine merge (proof := land l r) (bound := l.steps + (r.steps + 1 + 1)) (bytes := max l.peak r.peak) rfl rfl rfl (Nat.succ_pos _) ?_
    apply Reaches.choose (left links.1 i caller _ m le (start+1) _).immediate
    intro mid next
    by_cases h : x i = 0
    · erw [ite_eq_right (show ¬ (x i ≠ 0) from fun nz => nz h),dite_eq_left h]
      exact .bool (by decide)
    · erw [ite_eq_left h,dite_eq_right h]
      exact ((right links.2 ⟨i,h⟩ caller _ next mid _ _).immediate (Nat.le_add_right _ _)).normalized
  | @lor _ _ _ _ x _ _ _ l r left right =>
    refine merge (proof := lor l r) (bound := l.steps + (r.steps + 1 + 1)) (bytes := max l.peak r.peak) rfl rfl rfl (Nat.succ_pos _) ?_
    apply Reaches.choose (left links.1 i caller _ m le (start+1) _).immediate
    intro mid next
    by_cases h : x i = 0
    · erw [ite_eq_right (show ¬ (x i ≠ 0) from fun nz => nz h),dite_eq_left h]
      exact ((right links.2 ⟨i,h⟩ caller _ next mid _ _).immediate (Nat.le_add_right _ _)).normalized
    · erw [ite_eq_left h,dite_eq_right h]
      exact .bool (by decide)

theorem Prepared.run {proof : ComputesScalar ctx d x e} (ready : proof.Prepared) {ge : genv} (links : proof.Links ge)
    (i : I) (xi : ExternalCalls) (c : cont) (m : mem) :
    ∃ v final, ScalarResult d (d.observe (x i)) v ∧
      Run xi ge (proof.steps + 2) proof.peak (.Callstate (.Internal ready.fn) [] c m)
        (.Returnstate v (call_cont c) final) :=
  ready.finish i xi c m (proof.evaluate links i xi ready.fn c m _ _ _)

/-- A straight-line computation passes one expression to any consumer.
The recursion uses the existing emitter and does not choose another AST. -/
private theorem inlineCode (proof : ComputesScalar ctx d x e) (empty : proof.slots = []) :
    proof.steps = 0 ∧ proof.peak = 0 ∧ (∀ ge, proof.Links ge) ∧
    ∃ code, (∀ start use, proof.consume start use = use code) ∧ typeof code = scalarExprType d := by
  induction proof with
  | scalar a => exact ⟨rfl,rfl,fun _ => True.intro,_,fun _ _ => rfl,lowerScalarExpr_type a.term⟩
  | call | stored | apply | tern | land | lor => simp [slots,layout,shareArgs] at empty
  | toFloat _ _ ih | fromFloat _ _ _ ih | floatCast _ _ ih | floatNeg _ ih | floatNot _ ih
  | convert _ _ ih | unary _ _ _ _ ih =>
    obtain ⟨time,space,links,a,code,_⟩ := ih empty
    refine ⟨time,space,links,?_⟩
    unfold consume at code
    simp only [consume,layout,code]
    exact ⟨_,fun _ _ => rfl,rfl⟩
  | binary _ _ _ _ l r | floatBinary _ _ _ l r =>
    simp only [slots,layout,List.append_eq_nil_iff] at empty
    obtain ⟨time,space,links,a,first,_⟩ := l empty.1
    obtain ⟨time',space',links',b,second,_⟩ := r empty.2
    refine ⟨?_,?_,fun ge => ⟨links ge,links' ge⟩,?_⟩
    · rw [steps,time,time']
    · rw [peak,space,space']; rfl
    · unfold consume at first second
      simp only [consume,layout,consumeBoth,first,second]
      refine ⟨_,fun _ _ => rfl,?_⟩
      first | rfl | exact floatBinaryCode_type _ _ _

/-- Every admitted scalar computation with no calls or decisions returns
one typed Clight expression. This includes integer arithmetic on floating
comparisons. The entry and return are the only transitions in the frame.
No external definition or global environment assumption is needed. -/
theorem Prepared.inlineReturn {proof : ComputesScalar ctx d x e} (ready : proof.Prepared)
    (empty : exprCalls e = [] := by rfl) (straight : proof.decisions = 0 := by rfl) :
    ∃ code, typeof code = scalarExprType d ∧
      ready.fn = Parameters.returnExpr [] (scalarExprType d) code ∧
      ∀ (i : I) (ge : genv) (xi : ExternalCalls) (c : cont) (m : mem),
        ∃ v, ScalarResult d (d.observe (x i)) v ∧
          Run xi ge 2 0 (.Callstate (.Internal ready.fn) [] c m)
            (.Returnstate v (call_cont c) m) := by
  have noneNeeded : proof.slots = [] := List.length_eq_zero_iff.mp (by erw [slots_calls proof straight,empty]; rfl)
  obtain ⟨time,space,links,a,code,ty⟩ := proof.inlineCode noneNeeded
  refine ⟨a,ty,?_,?_⟩
  · erw [ready.fn_eq,noneNeeded,code]
    rfl
  intro i ge xi c m
  obtain ⟨v,last,obs,run⟩ := ready.run (links ge) i xi c m
  rw [time,space] at run
  obtain ⟨_,_,_,rfl,_,_,_,zero⟩ := Total.execution run
  have same : last = m := (zero rfl).1
  subst last
  exact ⟨_,obs,run⟩

/-- The scalar compiler supplies the entire return expression for a
checked term. No additional frame, statement or cast is inserted. -/
theorem Prepared.scalarReturn
    {a : CheckedScalarExpr (ScopedDraft globals) (fun _ : I => fun _ => none) d x}
    (ready : (scalar (ctx := ctx) a).Prepared) :
    ready.fn = Parameters.returnExpr [] (scalarExprType d) (lowerScalarExpr a.term) := rfl

/-- A prepared scalar and the stored function compiled from that very
proof have the same return expression in every global scope. -/
theorem scalarReturn_eq {a : CheckedScalarExpr (ScopedDraft globals) (fun _ : I => fun _ => none) d x}
    (h : a.Prepared (ctx.forActivation 0)) :
    ((scalar_prepared_iff ctx a).mpr h).fn =
      Parameters.returnExpr [] (scalarExprType d) (certifyScalarExpr a h).val := rfl

/-- This predicate describes the overlap with the integer grammar. It
does not participate in admission or code generation. A comparison of
two floats returns I32 but cannot be represented by an integer tree. -/
def integerTree {globals} {ctx : ScopedDraft globals} {I : Type v} {d : ScalarDecl}
    {x : I → d.Value} {e} (proof : ComputesScalar ctx d x e) : Bool :=
  match proof with
  | @ComputesScalar.scalar _ _ _ _d _ a =>
    match a.term with
    | .integer _ => true
    | _ => false
  | @ComputesScalar.convert _ _ _ _ _ _ _kind a | @ComputesScalar.unary _ _ _ _j _ _ _ _op _ a _ =>
    a.integerTree
  | @ComputesScalar.binary _ _ _ _ _ _dst _ _ _ _ _ _ l r _ => l.integerTree && r.integerTree
  | _ => false

/-- The overlap includes any original integer tree and all integer
operations on that fragment. -/
private def Straight : {d : ScalarDecl} → {x : I → d.Value} → {e : CExpr (ScopedDraft globals) d.type} →
    ComputesScalar ctx d x e → Prop
  | .integer j, x, e, proof =>
    ∃ a : CheckedInteger (ScopedDraft globals) (fun _ : I => fun _ => none) j x,
      a.term.expr = e ∧ ∀ start use, proof.consume start use = use (lowerInteger a.term.tree)
  | _, _, _, _ => False

/-- Reconstruct one checked term for the entire input family. Even inside a
larger continuation, the pure part emits exactly the ordinary integer code. -/
private theorem pureCode (proof : ComputesScalar ctx d x e) (integer : proof.integerTree = true) :
    proof.Straight := by
  induction proof with
  | scalar a =>
    obtain ⟨t,valid⟩ := a
    cases t <;> try contradiction
    case integer j t y =>
      refine ⟨⟨t,?_⟩,rfl,fun _ _ => rfl⟩
      intro i
      have run := valid i
      cases run with
      | integer ok => exact ok
  | call | stored | apply | tern | land | lor | toFloat | fromFloat | floatCast | floatNeg | floatNot
  | floatBinary => contradiction
  | convert dst arg ih =>
    obtain ⟨a,rfl,code⟩ := ih integer
    refine ⟨a.cast dst,rfl,fun start use => ?_⟩
    unfold consume at code
    simp only [consume,layout,code]
    rfl
  | @unary _ _ _ j y z t op wide arg defined ih =>
    obtain ⟨a,rfl,code⟩ := ih integer
    refine ⟨⟨.unary op j wide a.term,fun i => .unary op wide (a.evaluates i) (defined i)⟩,
      rfl,fun start use => ?_⟩
    unfold consume at code
    simp only [consume,layout,code]
    simp only [IntegerTerm.tree,lowerInteger,lowerIntegerWith,IntegerTerm.tree_kind,IntegerDecl.kind,wide]
  | @binary _ _ _ l r d y z out u v op left right defined ihL ihR =>
    rw [integerTree,Bool.and_eq_true] at integer
    obtain ⟨a,rfl,first⟩ := ihL integer.1
    obtain ⟨b,rfl,second⟩ := ihR integer.2
    cases op
    case' ring f w =>
      refine ⟨⟨.ring f _ w a.term b.term,fun i => .ring f w (a.evaluates i) (b.evaluates i)
        (defined i)⟩,rfl,?_⟩
    case' division f w =>
      refine ⟨⟨.division f _ w a.term b.term,fun i => by
        rw [(defined i).2]
        exact .division f w (a.evaluates i) (b.evaluates i) (defined i).1⟩,rfl,?_⟩
    case' bitwise f w =>
      refine ⟨⟨.bitwise f _ w a.term b.term,fun i => by
        rw [show out i = _ from defined i]
        exact .bitwise f w (a.evaluates i) (b.evaluates i)⟩,rfl,?_⟩
    case' compare f w =>
      refine ⟨⟨.compare f _ w a.term b.term,fun i => by
        rw [show out i = _ from defined i]
        exact .compare f w (a.evaluates i) (b.evaluates i)⟩,rfl,?_⟩
    case' shift f w =>
      refine ⟨⟨.shift f _ _ w a.term b.term,fun i => .shift f w (a.evaluates i) (b.evaluates i)
        (defined i)⟩,rfl,?_⟩
    all_goals
      intro start use
      unfold consume at first second
      simp only [consume,layout,consumeBoth,first,second]
      simp only [IntegerTerm.tree,lowerInteger,lowerIntegerWith,BinaryInteger.node,BinaryInteger.target]
      try congr 3
    case ring.e_ty => exact (IntegerTerm.tree_kind (.ring f l w a.term b.term)).symm
    case division.e_ty => exact (IntegerTerm.tree_kind (.division f l w a.term b.term)).symm
    case bitwise.e_ty => exact (IntegerTerm.tree_kind (.bitwise f l w a.term b.term)).symm
    case shift.e_ty => exact (IntegerTerm.tree_kind (.shift f l r w a.term b.term)).symm

/-- On the integer fragment the entire function, including the empty temporary list,
is exactly the ordinary return of the checked integer expression. -/
theorem Prepared.noCalls {x : I → Int} {e} {proof : ComputesInt ctx k x e} (ready : proof.Prepared)
    (empty : exprCalls e = [] := by rfl) (straight : proof.decisions = 0 := by rfl)
    (integer : proof.integerTree = true := by rfl) :
    ∃ a : CheckedInteger (ScopedDraft globals) (fun _ : I => fun _ => none) (.fixed k) x,
      a.term.expr = e ∧ ready.fn = Parameters.returnExpr [] (intType k) (lowerInteger a.term.tree) := by
  obtain ⟨a,same,code⟩ := proof.pureCode integer
  have noneNeeded : proof.slots = [] := List.length_eq_zero_iff.mp (by erw [slots_calls proof straight,empty]; rfl)
  refine ⟨a,same,?_⟩
  erw [ready.fn_eq,noneNeeded,code]
  rfl

end CExpr.ComputesScalar

/-- Each call names the exact prior definition. A registry with all
of those implementations satisfies the execution premise. -/
def CFunc.CallLowering (p : CProgram.{v}) : CFunc.{v} → Prop
  | @CFunc.withBinding _ _ _ _ _ proof =>
    proof.Links (programFindFunc p) ∧
      match proof with
      | .scalar b ready => b.Implements (b.lower ready)
      | .pointer b ready => b.Implements (b.lower ready)
      | .continued c ready => c.Implements (c.lower ready)
  | .withWriter r => r.Implements r.implementation
  | .withProcedure _ proof => proof.Links (programFindFunc p) ∧ proof.Implements proof.lower
  | .withTraversal op ready => op.Implements (op.lower ready)
  | @CFunc.withCall _ _ _ body n _ _ _ path =>
    path.linkedIn p ∧ ∀ ge, path.Links ge →
    ∀ i xi k m, ∃ tests, tests ≤ body.tests ∧ ∃ v, ScalarResult body.decl (body.decl.observe (body.value i)) v ∧
      Silent xi ge (tests + (2 + 6*(n+1))) (.Callstate (.Internal path.fn) [] k m)
        (.Returnstate v (call_cont k) m)
  | .withParameters b ready => IntegerCall.ParameterImplementation b ready (IntegerCall.deliverParameters b ready).val
  | @CFunc.withComputed _ _ _ k x _ proof ready =>
    proof.Linked p ∧ ∀ ge, proof.Links ge →
      ∀ i xi c m, ∃ v final, ScalarResult k (k.observe (x i)) v ∧
        CExpr.ComputesScalar.Run xi ge (proof.steps + 2) proof.peak (.Callstate (.Internal ready.fn) [] c m)
          (.Returnstate v (call_cont c) final)
  | _ => False

/-- Every position retains the implementation proof for its own kind
of body. A caller must also refer to the exact registered definition. -/
theorem ProgramMeetsSpec.body_lowering {p : CProgram.{v}} (spec : ProgramMeetsSpec p)
    {slot : Nat} {f : CFunc.{v}} (found : programFindFunc p slot = some f) :
    f.ExpressionLowering ∨ f.StepsLowering ∨ f.CallLowering p := by
  have link := spec.linked f (List.mem_of_getElem? found)
  cases spec.definition found with
  | @binding _ _ _ _ body proof =>
    cases proof with
    | scalar b ready => exact .inr (.inr ⟨link,b.lowering ready⟩)
    | pointer b ready => exact .inr (.inr ⟨link,b.lowering ready⟩)
    | continued c ready => exact .inr (.inr ⟨link,c.lowering ready⟩)
  | @writer _ r => exact .inr (.inr r.lowering)
  | @procedure _ proof => exact .inr (.inr ⟨link,proof.lowering⟩)
  | @traversal op ctx ready => exact .inr (.inr (op.lowering ready))
  | defined => exact .inl (CFunc.Body.lowering _ _)
  | @parameters _ _ _ _ _ _ b ready => exact .inr (.inr (IntegerCall.deliverParameters b ready).property)
  | caller => exact .inr (.inr ⟨link,fun _ links => CFunc.Body.Chain.run _ links⟩)
  | computed => exact .inr (.inr ⟨link,fun _ links => CExpr.ComputesScalar.Prepared.run _ links⟩)
  | @steps lit update observe body need ready =>
    exact .inr (.inl ⟨lit,update,observe,body,need,ready,rfl,
      fun n => ⟨CFunc.usage_fits _ n,Copy.body_costs body n⟩,Copy.correct ready⟩)

def CFunc.ReturnsScalar.function {f : CFunc} (closed : f.ReturnsScalar) : function := by
  cases f with
  | @withBody _ _ ts _ proto _ body =>
    cases ts with
    | nil => exact body.closedFunction
    | cons _ _ =>
      have frame : (CFunc.withBody proto body).ParameterBody := closed
      exact IntegerCall.storedFunction frame
  | withBinding _ proof =>
    cases proof with
    | scalar b ready => exact b.lower ready
    | pointer | continued => exact False.elim closed
  | withParameters b ready => exact (IntegerCall.deliverParameters b ready).val
  | withCall _ path => exact path.fn
  | withComputed _ ready => exact ready.fn
  | withWriter | withProcedure | withTraversal | withSteps | measured | leaf => exact False.elim closed

open IntegerCall in
theorem CFunc.ReturnsScalar.scalar_eq {I : Type u} {ks} {vs : I → ParamValues ks}
    {d : ScalarDecl} {out : I → d.Value} {limits : ScopedDraft (parameterTypes ks)}
    (b : ScalarBodyFor ks d vs out) (ready : b.Prepared limits.forReturn) :
    (CFunc.scalarParameters b ready).function = (deliverScalar b ready).val := by
  cases ks with
  | nil => exact CFunc.Body.closedScalar b ready
  | cons k ks =>
    have present : (scalarDefinition b ready).ParameterBody := CFunc.scalarParameters b ready
    exact stored_eq b ready present

def CFunc.ClosedExpression.function {f : CFunc} (closed : f.ClosedExpression) : function :=
  closed.scalar.function

namespace CProgram

/-- The linker consumes only definitions selected by the admitted
source family. There is one positional map for both registry fragments. -/
def libraryFunction {f : CFunc} (ok : LibraryBody f) : function := by
  cases f with
  | withWriter r => exact r.implementation
  | withProcedure _ proof => exact proof.lower
  | withTraversal op ready => exact op.lower ready
  | withBinding _ proof =>
    cases proof with
    | scalar b ready => exact b.lower ready
    | pointer b ready => exact b.lower ready
    | continued c ready => exact c.lower ready
  | _ => simp only [LibraryBody] at ok; exact ok.function

namespace FunctionRegistry
variable {p : CProgram.{u}} {supported : CFunc.{u} → Prop}
    (h : p.FunctionRegistry supported) (lower : ∀ {f}, supported f → function)

private def entries : List (ident × globdef Clight.fundef Ctypes.type) :=
  List.ofFn fun j : Fin (programFuncs p).length =>
    (poolId 0 j, .Gfun (.Internal (lower (h.bodies _ (List.get_mem (programFuncs p) j)))))

private def assemble : program :=
  ⟨h.entries lower,(h.entries lower).map Prod.fst,poolId 0 p.main,[],PTree.empty _,rfl⟩

private theorem unique :
    ((image (h.assemble lower)).prog_defs.map Prod.fst).Nodup := by
  change ((h.entries lower).map Prod.fst).Nodup
  simp only [entries,List.map_ofFn,Function.comp_def]
  apply List.nodup_iff_eq_of_getElem_eq.mpr
  intro i j hi hj same
  rw [List.getElem_ofFn hi,List.getElem_ofFn hj] at same
  exact poolId_injective same

private theorem member {slot : Nat} {f : CFunc.{u}}
    (found : programFindFunc p slot = some f) :
    (poolId 0 slot,.Gfun (.Internal (lower (h.bodies f (List.mem_of_getElem? found))))) ∈
      (image (h.assemble lower)).prog_defs := by
  obtain ⟨lt,rfl⟩ := List.getElem?_eq_some_iff.mp found
  exact List.mem_ofFn.mpr ⟨⟨slot,lt⟩,rfl⟩

private theorem initialized :
    ∃ m, Genv.init_mem (image (h.assemble lower)) = some m := by
  apply init_exists
  intro id v member
  change (id,.Gvar v) ∈ h.entries lower at member
  obtain ⟨j,eq⟩ := List.mem_ofFn.mp member
  cases eq

end FunctionRegistry

namespace LibraryRegistry
variable {p : CProgram.{u}} (h : p.LibraryRegistry)

def linked := h.assemble libraryFunction

theorem distinct : ((image h.linked).prog_defs.map Prod.fst).Nodup :=
  h.unique libraryFunction

theorem atSlot {slot : Nat} {f : CFunc.{u}} (found : programFindFunc p slot = some f) :
    (poolId 0 slot,.Gfun (.Internal (libraryFunction (h.bodies f (List.mem_of_getElem? found))))) ∈
      (image h.linked).prog_defs :=
  h.member libraryFunction found

theorem memory : ∃ m, Genv.init_mem (image h.linked) = some m :=
  h.initialized libraryFunction

end LibraryRegistry
end CProgram

namespace CProgram.ScalarRegistry
variable {p : CProgram.{u}}

def definitions (h : p.ScalarRegistry) := h.entries CFunc.ReturnsScalar.function

def linked (h : p.ScalarRegistry) := h.assemble CFunc.ReturnsScalar.function

theorem distinct (h : p.ScalarRegistry) :
    ((image h.linked).prog_defs.map Prod.fst).Nodup :=
  h.unique CFunc.ReturnsScalar.function

theorem atSlot (h : p.ScalarRegistry) {slot : Nat} {f : CFunc.{u}}
    (found : programFindFunc p slot = some f) :
    (poolId 0 slot,.Gfun (.Internal (h.bodies f (List.mem_of_getElem? found)).function)) ∈
      (image h.linked).prog_defs :=
  h.member CFunc.ReturnsScalar.function found

variable {α : Type} [IsCType α] {term : CExpr DraftCtx α} {body : CFunc.Body.{u} [] term}
    {n : Nat} {dt dm : Nat → Nat} {cost : SourceCosts}
    {slot : Nat}

theorem resolves (h : p.ScalarRegistry) (path : body.Chain n dt dm (@cost))
    (found : programFindFunc p slot = some path.definition) :
    Resolves (globalenv h.linked) empty_env (poolId 0 slot) (.Internal path.fn) []
      (scalarExprType body.decl) := by
  have here := h.atSlot found
  apply resolvesFunction h.distinct _ path.fnSignature
  cases path <;> exact here

/-- Recover every resolution from the registry, including the exact body
at each intermediate slot. No implementation premises are left for a client. -/
theorem links (h : p.ScalarRegistry) (path : body.Chain n dt dm (@cost))
    (found : programFindFunc p slot = some path.definition) :
    path.Links (globalenv h.linked) := by
  induction path generalizing slot with
  | base => exact True.intro
  | push prior _ ref _ _ ih =>
    have next : programFindFunc p ref.toNat = some prior.definition :=
      h.spec.linked _ (List.mem_of_getElem? found)
    exact ⟨h.resolves prior next,ih next⟩

/-- A registry of functions has an initial memory independently of the
choice of entry. The exact slot and signed entry type still govern startup. -/
theorem memory (h : p.ScalarRegistry) :
    ∃ m, Genv.init_mem (image h.linked) = some m :=
  h.initialized CFunc.ReturnsScalar.function

section
open IntegerCall Parameters
variable {I : Type u} {ks} {vs : I → ParamValues ks} {d : ScalarDecl}
    {out : I → d.Value} {limits : ScopedDraft (parameterTypes ks)}

theorem registeredReturn {K : Type} {decl : K → ScalarDecl} {keys : List K}
    {values : I → (j : Fin keys.length) → (decl (keys.get j)).Input} {term}
    (callee : PreparedReturn decl keys values d out term)
    (closed : callee.definition.ReturnsScalar) : closed.function = callee.fn := by
  cases callee with
  | integer b ready => exact CFunc.ReturnsScalar.scalar_eq b ready
  | scalar => rfl

theorem resolveReturn (h : p.ScalarRegistry) {K : Type} {decl : K → ScalarDecl} {keys : List K}
    {values : I → (j : Fin keys.length) → (decl (keys.get j)).Input} {term}
    (callee : PreparedReturn decl keys values d out term) (pos : Nat)
    (found : programFindFunc p pos = some callee.definition) :
    Resolves (globalenv h.linked) empty_env (poolId 0 pos) (.Internal callee.fn)
      (keys.map fun k => scalarExprType (decl k)) (scalarExprType d) := by
  refine resolvesFunction h.distinct ?_ callee.signature
  rw [← registeredReturn callee (h.bodies _ (List.mem_of_getElem? found))]
  exact h.atSlot found

theorem parametersAt (h : p.ScalarRegistry) {ds} {values : I → ScalarDecl.Arguments ds}
    {budget : ScopedDraft (ds.map ScalarDecl.type)}
    (b : ScalarDecl.Body ds d values out) (ready : b.Prepared budget.forReturn) (pos : Nat)
    (found : programFindFunc p pos = some (.withParameters b ready) := by rfl) :
    Resolves (globalenv h.linked) empty_env (poolId 0 pos) (.Internal (deliverParameters b ready).val)
      (ds.map scalarExprType) (scalarExprType d) ∧
    ∀ i xi m size, Returns standard (costsFor (frameSize id ds)) size xi (globalenv h.linked)
      (.Internal (deliverParameters b ready).val) (actuals (frameBindings id (values i) 0)) m
      (fun tr v after => tr = E0 ∧ ScalarResult d (d.observe (out i)) v ∧
        v = scalarDatum d.kind (d.stored (out i)) ∧
        Mem.unchanged_on (fun p _ => Mem.valid_block m p) m after) :=
  ⟨h.resolveReturn (.scalar b ready) pos found,
    fun i xi m n => (deliverParameters b ready).property.returns i xi _ m n⟩

/-- Execute the parameterized function in the actual registry. The
arguments, result and size of the released frame come from its source
construction. Each input may start with any caller memory. -/
theorem scalarAt (h : p.ScalarRegistry) (b : ScalarBodyFor ks d vs out)
    (ready : b.Prepared limits.forReturn) (pos : Nat)
    (found : programFindFunc p pos = some (scalarDefinition b ready) := by rfl) :
    Resolves (globalenv h.linked) empty_env (poolId 0 pos) (.Internal (deliverScalar b ready).val)
      (ks.map intType) (scalarExprType d) ∧
    ∀ i xi m size, Returns standard (costsFor (parameterBytes ks)) size xi (globalenv h.linked)
      (.Internal (deliverScalar b ready).val) (actuals (bindingsFor (vs i) 0)) m
      (fun tr v after => tr = E0 ∧ ScalarResult d (d.observe (out i)) v ∧
        v = scalarDatum d.kind (d.stored (out i)) ∧
        Mem.unchanged_on (fun p _ => Mem.valid_block m p) m after) := by
  exact ⟨h.resolveReturn (.integer b ready) pos found,
    fun i xi m n => (deliverScalar b ready).property.returns i xi _ m n⟩

/-- Deliver a call to this exact registry slot. Slot lookup supplies the
link, and the registry supplies an initialized caller state for every
input. A client provides no target identifier or resolution hypothesis. -/
def deliverScalarCall (h : p.ScalarRegistry) {scope} {ctx : ScopedDraft scope}
    {sz sg} {a : CExpr (ScopedDraft scope) (CIntType sz sg)} {tree : Control a}
    {k : IntegerModel.IntKind} {bindings : I → IntegerBindings} {x : I → Int}
    {budget : ScopedDraft (parameterTypes [k])}
    (size : I → Nat) (extras : Rules ctx.rs)
    (arg : Control.Prepared ctx tree bindings x)
    (b : ScalarBodyFor [k] d (fun i => singleton k (x i)) out)
    (ready : b.Prepared budget.forReturn)
    (ref : CVarRef (ScopedDraft scope) (CFunctionType (params k) false d.type))
    (resources : CExpr.ResourceProof ctx ((scalarDefinition b ready).invoke ref rfl (terms k a)) :=
      by exact sourceResources)
    (accounted : (scalarDefinition b ready).Accounted ctx ref.toNat := by exact sourceCosts)
    (found : programFindFunc p ref.toNat = some (scalarDefinition b ready) := by rfl)
    [SupportsPure extras ctx.store] [Supports (frameHistory (bytes k)) extras ctx.store]
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick) :
    let id := poolId 0 ref.toNat
    let call := assignScalar size extras arg b ready ref resources accounted id tick
    {code : statement // code = call.code ∧
      (∃ m, Genv.init_mem (image h.linked) = some m ∧
        ∀ i, ∃ le, IntegerMatches ((bindings i).inScope scope) le ∧
          call.entry i Main.noProviders (globalenv h.linked) empty_env le m) ∧
      ∀ i le, IntegerMatches ((bindings i).inScope scope) le →
        ∀ xi fn c m, ScalarExecution size extras arg b ready ref resources accounted id tick
          code i (globalenv h.linked) empty_env le xi fn c m} := by
  intro id call
  have link := (h.scalarAt b ready ref.toNat found).1
  refine ⟨call.code,rfl,?_,fun i le matched xi fn c m =>
    scalar_implements size extras arg b ready ref resources accounted id tick i xi fn c m link matched⟩
  obtain ⟨m,init⟩ := h.memory
  refine ⟨m,init,fun i => ⟨_,(bindings i).initialized scope,?_⟩⟩
  exact scalar_entry size extras arg b ready ref resources accounted id tick link ((bindings i).initialized scope)

/-- An admitted helper extends the linked image with the very same
function proved by the standalone parameter compiler. -/
theorem scalarDelivery_iff (h : p.ScalarRegistry) (b : ScalarBodyFor ks d vs out)
    (limits : ScopedDraft (parameterTypes ks)) :
    (∃ (ready : b.Prepared limits.forReturn)
       (next : (p.addFunction (scalarDefinition b ready)).ScalarRegistry) (fn : function),
       ScalarImplementation b ready fn ∧ (∃ m, Genv.init_mem (image next.linked) = some m) ∧
       Resolves (globalenv next.linked) empty_env (poolId 0 (programFuncs p).length) (.Internal fn)
         (ks.map intType) (scalarExprType d) ∧
       ∀ other, Resolves (globalenv next.linked) empty_env (poolId 0 (programFuncs p).length)
         (.Internal other) (ks.map intType) (scalarExprType d) → other = fn) ↔
    Nonempty I ∧ CExpr.ResourceProof limits b.term.expr ∧
      limits.requiresCost ⟨CFunc.returnWork b.term.expr⟩ ⟨CFunc.returnCells b.term.expr⟩ ∧
      limits.requiresResources (SourceCosts.activation (b.term.expr.operationCharges none)
        (parameterTypes ks).length) ∧
      p.requiresCost ⟨fun n => max (programWorstTime p n) (CFunc.returnWork b.term.expr n)⟩
        ⟨fun n => max (programWorstMem p n) (CFunc.returnCells b.term.expr n)⟩ := by
  refine Iff.trans ?_ (h.scalarAdmission b limits)
  constructor
  · rintro ⟨ready,next,_⟩
    exact ⟨ready,next⟩
  · rintro ⟨ready,next⟩
    have link := (next.scalarAt b ready (programFuncs p).length
      (installed p (scalarDefinition b ready))).1
    refine ⟨ready,next,_,(deliverScalar b ready).property,next.memory,link,?_⟩
    intro other also
    exact Ctypes.fundef.Internal.inj (also.unique link).1

end

private theorem startup (h : p.ScalarRegistry) {fn : function}
    (resolved : Resolves (globalenv h.linked) empty_env (poolId 0 p.main) (.Internal fn) []
      (intType .s32)) :
    ∃ m, initial_state h.linked (.Callstate (.Internal fn) [] .Kstop m) := by
  obtain ⟨m,init⟩ := h.memory
  obtain ⟨sig,_,block,symbol,found⟩ := resolved
  rw [Genv.find_funct_find_funct_ptr _ _ _ _] at found
  exact ⟨m,.intro block _ _ init symbol found sig⟩

theorem initialized (h : p.ScalarRegistry) (path : body.Chain n dt dm (@cost))
    (entry : programFindFunc p p.main = some path.definition)
    (signed : body.decl = .integer (.fixed .s32)) :
    ∃ m, initial_state h.linked (.Callstate (.Internal path.fn) [] .Kstop m) := by
  have resolved := h.resolves path entry
  rw [signed] at resolved
  exact h.startup resolved

theorem computedLinks (h : p.ScalarRegistry) {globals} {scope : ScopedDraft globals}
    {I : Type u} {d : ScalarDecl} {x : I → d.Value} {e} (proof : CExpr.ComputesScalar scope d x e)
    (linked : proof.Linked p) : proof.Links (globalenv h.linked) := by
  induction proof with
  | scalar => exact True.intro
  | call path _ _ ref _ =>
    have found : programFindFunc p ref.toNat = some path.definition := linked
    exact ⟨h.resolves path found,h.links path found⟩
  | stored callee _ _ ref ih =>
    obtain ⟨ready,found⟩ := linked
    refine ⟨ready,resolvesFunction h.distinct (h.atSlot found) ready.signature,?_⟩
    exact ih (h.spec.linked _ (List.mem_of_getElem? found))
  | apply _ callee _ _ ref ih =>
    exact ⟨fun j => ih j (CExpr.ComputesScalar.allArgs_iff.mp linked.1 j),h.resolveReturn callee ref.toNat linked.2⟩
  | toFloat _ _ ih | fromFloat _ _ _ ih | floatCast _ _ ih | floatNeg _ ih | floatNot _ ih
  | convert _ _ ih | unary _ _ _ _ ih => exact ih linked
  | binary _ _ _ _ l r | floatBinary _ _ _ l r | land _ _ l r | lor _ _ l r => exact ⟨l linked.1,r linked.2⟩
  | tern _ _ _ _ g t f => exact ⟨g linked.1,t linked.2.1,f linked.2.2⟩

/-- The linked definition at any computed slot implements its result in
every caller frame. Only an entry selected for startup must return I32. -/
theorem computedAt (h : p.ScalarRegistry) {globals} {ctx : ScopedDraft globals}
    {I : Type u} {d : ScalarDecl} {x : I → d.Value} {e} {tree : CExpr.ComputesScalar ctx d x e}
    (ready : tree.Prepared) (slot : Nat)
    (found : programFindFunc p slot = some (.withComputed tree ready)) :
    Resolves (globalenv h.linked) empty_env (poolId 0 slot) (.Internal ready.fn) [] (scalarExprType d) ∧
    tree.Links (globalenv h.linked) ∧
    ∀ i xi c m, ∃ v final, ScalarResult d (d.observe (x i)) v ∧
      CExpr.ComputesScalar.Run xi (globalenv h.linked) (tree.steps + 2) tree.peak
        (.Callstate (.Internal ready.fn) [] c m)
        (.Returnstate v (call_cont c) final) := by
  have links := h.computedLinks tree (h.spec.linked _ (List.mem_of_getElem? found))
  exact ⟨resolvesFunction h.distinct (h.atSlot found) ready.signature,links,ready.run links⟩

theorem position (h : p.ScalarRegistry) {j : Nat} {g : CFunc.{u}}
    (found : programFindFunc p j = some g) :
    h.definitions[j]? = some (poolId 0 j,.Gfun (.Internal
      (h.bodies _ (List.mem_of_getElem? found)).function)) := by
  obtain ⟨lt,rfl⟩ := List.getElem?_eq_some_iff.mp found
  exact List.getElem?_eq_some_iff.mpr ⟨by rw [definitions,FunctionRegistry.entries,List.length_ofFn]; exact lt,
    List.getElem_ofFn _⟩

/-- The shared registry compiler preserves the old definitions literally.
Extending the registry emits just the new function at the fresh slot. -/
private theorem append_image (h : p.ScalarRegistry) {f : CFunc.{u}} (scalar : f.ReturnsScalar)
    {q : CProgram.{u}} (next : q.ScalarRegistry)
    (extension : programFuncs q = programFuncs p ++ [f]) :
    next.definitions = h.definitions ++ ([(poolId 0 (programFuncs p).length,.Gfun (.Internal scalar.function))] :
      List (ident × globdef Clight.fundef Ctypes.type)) := by
  have length : h.definitions.length = (programFuncs p).length := List.length_ofFn
  have size : next.definitions.length = (programFuncs p).length + 1 := by
    rw [definitions,FunctionRegistry.entries,List.length_ofFn,extension,List.length_append,List.length_singleton]
  apply List.ext_getElem?
  intro j
  rcases Nat.lt_trichotomy j (programFuncs p).length with old | rfl | after
  · have found : programFindFunc p j = some _ := List.getElem?_eq_getElem old
    have same : programFindFunc q j = some ((programFuncs p)[j]) := by
      unfold programFindFunc
      rw [extension,List.getElem?_append_left old]
      exact found
    rw [List.getElem?_append_left (by omega),h.position found,next.position same]
  · rw [List.getElem?_append_right (by omega),length,Nat.sub_self]
    have here : programFindFunc q (programFuncs p).length = some f := by
      unfold programFindFunc
      rw [extension,List.getElem?_append_right (Nat.le_refl _),Nat.sub_self]
      rfl
    refine (next.position here).trans ?_
    rfl
  · rw [List.getElem?_eq_none (by omega),List.getElem?_eq_none (by
          rw [List.length_append,length,List.length_singleton]; omega)]

theorem append_function (h : p.ScalarRegistry) {f : CFunc.{u}} (scalar : f.ReturnsScalar)
    (next : (p.addEntry f).ScalarRegistry) :
    next.definitions = h.definitions ++ ([(poolId 0 (programFuncs p).length,.Gfun (.Internal scalar.function))] :
      List (ident × globdef Clight.fundef Ctypes.type)) :=
  h.append_image scalar next (extended _ _)

open IntegerCall in
/-- Appending a helper preserves the old entry and every earlier body.
The new code is identical to the standalone verified function. -/
theorem appendScalar_eq (h : p.ScalarRegistry) {I : Type u} {ks} {vs : I → ParamValues ks}
    {d : ScalarDecl} {out : I → d.Value} {limits : ScopedDraft (parameterTypes ks)}
    (b : ScalarBodyFor ks d vs out) (ready : b.Prepared limits.forReturn)
    (next : (p.addFunction (scalarDefinition b ready)).ScalarRegistry) :
    (p.addFunction (scalarDefinition b ready)).main = p.main ∧
    next.definitions = h.definitions ++ ([(poolId 0 (programFuncs p).length,
      .Gfun (.Internal (deliverScalar b ready).val))] : List (ident × globdef Clight.fundef Ctypes.type)) := by
  rw [← CFunc.ReturnsScalar.scalar_eq b ready]
  exact ⟨rfl,h.append_image _ next (extended _ _)⟩

open IntegerCall in
theorem appendParameters_eq (h : p.ScalarRegistry) {I : Type u} {ds} {vs : I → ScalarDecl.Arguments ds}
    {d : ScalarDecl} {out : I → d.Value} {budget : ScopedDraft (ds.map ScalarDecl.type)}
    (b : ScalarDecl.Body ds d vs out) (ready : b.Prepared budget.forReturn)
    (next : (p.addFunction (.withParameters b ready)).ScalarRegistry) :
    (p.addFunction (.withParameters b ready)).main = p.main ∧
    next.definitions = h.definitions ++ ([(poolId 0 (programFuncs p).length,
      .Gfun (.Internal (deliverParameters b ready).val))] : List (ident × globdef Clight.fundef Ctypes.type)) :=
  ⟨rfl,h.append_image (f := .withParameters b ready) True.intro next (extended _ _)⟩

/-- Adding a stored computation as a helper preserves both the entry and
the complete compiled function, including the types of its temporaries. -/
theorem appendComputed_eq (h : p.ScalarRegistry) {globals} {ctx : ScopedDraft globals}
    {I : Type u} {d : ScalarDecl} {x : I → d.Value} {e} {tree : CExpr.ComputesScalar ctx d x e}
    (ready : tree.Prepared)
    (next : (p.addFunction (.withComputed tree ready)).ScalarRegistry) :
    (p.addFunction (.withComputed tree ready)).main = p.main ∧
    next.definitions = h.definitions ++ ([(poolId 0 (programFuncs p).length,
      .Gfun (.Internal ready.fn))] : List (ident × globdef Clight.fundef Ctypes.type)) :=
  ⟨rfl,h.append_image (f := .withComputed tree ready) True.intro next (extended _ _)⟩

theorem append_eq (h : p.ScalarRegistry) (path : body.Chain n dt dm (@cost))
    (next : (p.addEntry path.definition).ScalarRegistry) :
    next.definitions = h.definitions ++ ([(poolId 0 (programFuncs p).length,.Gfun (.Internal path.fn))] :
      List (ident × globdef Clight.fundef Ctypes.type)) := by
  have eq := h.append_function (f := path.definition)
    (next.bodies _ (List.mem_of_getElem? (installed _ _))) next
  cases path <;> exact eq

end CProgram.ScalarRegistry

namespace CProgram.ClosedExpressions
variable {p : CProgram.{u}} {e : CExpr DraftCtx CInt32Type} {b : CFunc.Body.{u} [] e}

def definitions (h : p.ClosedExpressions b) := h.registry.definitions
def linked (h : p.ClosedExpressions b) := h.registry.linked

theorem distinct (h : p.ClosedExpressions b) :
    ((image h.linked).prog_defs.map Prod.fst).Nodup := h.registry.distinct

theorem atSlot (h : p.ClosedExpressions b) {slot : Nat} {f : CFunc.{u}}
    (found : programFindFunc p slot = some f) :
    (poolId 0 slot,.Gfun (.Internal (h.bodies f (List.mem_of_getElem? found)).function)) ∈
      (image h.linked).prog_defs := h.registry.atSlot found

/-- Every slot resolves to its own definition, also when different
functions have the same signature or exactly the same body. -/
theorem resolves (h : p.ClosedExpressions b) {slot : Nat} {α : Type} [IsCType α]
    {params : CVarScope []} {proto : CFunctionType params false α}
    {term : CExpr DraftCtx α} {body : CFunc.Body.{u} [] term}
    (found : programFindFunc p slot = some (mkFuncWithBody proto body)) :
    Resolves (globalenv h.linked) empty_env (poolId 0 slot) (.Internal body.closedFunction) []
      (scalarExprType body.decl) :=
  resolvesFunction h.distinct (h.atSlot found) body.closedSignature

theorem initialized (h : p.ClosedExpressions b) :
    ∃ m, initial_state h.linked (.Callstate (.Internal b.closedFunction) [] .Kstop m) := by
  exact h.registry.initialized (CFunc.Body.Chain.base (body := b)) h.entry h.signed

private theorem signedValue {d : ScalarDecl} {x : d.Value} {v}
    (signed : d = .integer (.fixed .s32)) (obs : ScalarResult d (d.observe x) v) :
    let z : Int := cast (congrArg ScalarDecl.Value signed) x
    IntegerModel.InRange .s32 z ∧ v = represent z := by
  subst d
  exact ⟨obs.1,obs.2.1⟩

/-- Closed entries with no frame preserve every intermediate memory.
Parameter frames preserve all previous blocks and release their bytes.
Additional target laws must apply to the corresponding histories. -/
def ExitAt {globals : List Type} (ctx : ScopedDraft globals) (result : Int) (limit peak : Nat)
    (start : state) (xs : History) (last : state) : Prop :=
  final_state last (word result) ∧ events xs = E0 ∧
    match peak with
    | 0 => memoryOf last = memoryOf start ∧ (∀ x ∈ xs, memoryOf x.2 = memoryOf start) ∧
      Budget start xs last limit 0 0 ∧
      ∀ n (extras : Rules ctx.rs) [SupportsPure extras ctx.store],
        extras.Holds ctx.store n start xs last
    | p+1 => Mem.unchanged_on (fun b _ => Mem.valid_block (memoryOf start) b)
        (memoryOf start) (memoryOf last) ∧ Budget start xs last limit (p+1) 0 ∧
      ∀ n (extras : Rules ctx.rs) [Supports (CExpr.ComputesScalar.effects limit (p+1)) extras ctx.store],
        extras.Holds ctx.store n start xs last

abbrev Exit {globals : List Type} (ctx : ScopedDraft globals) (result : Int) (limit : Nat) :=
  ExitAt ctx result limit 0

private theorem exit_of_run {globals : List Type} (ctx : ScopedDraft globals)
    {code : program} {start : state} {xi : ExternalCalls} {fn : function} {m after : mem}
    {z : Int} {limit peak : Nat} (begins : initial_state code start)
    (initial : initial_state code (.Callstate (.Internal fn) [] .Kstop m))
    (run : CExpr.ComputesScalar.Run xi (globalenv code) limit peak
      (.Callstate (.Internal fn) [] .Kstop m) (.Returnstate (represent z) .Kstop after)) :
    Total xi (globalenv code) start (ExitAt ctx z limit peak start) := by
  cases Main.initial_unique initial begins
  apply Total.weaken (Total.record run)
  rintro xs last ⟨actual,eq,facts⟩
  refine ⟨by rw [eq]; exact .intro _ _,facts.1,?_⟩
  cases peak with
  | zero =>
    obtain ⟨same,kept⟩ := facts.2.2.2 rfl
    refine ⟨same,kept,facts.2.1,fun size _ support => ?_⟩
    exact support.sound size actual ⟨xs.length,last,rfl,rfl,facts.1,kept,Nat.le_refl _,
      facts.2.1.space,facts.2.1.exit⟩
  | succ p =>
    exact ⟨facts.2.2.1,facts.2.1,fun size _ support => support.sound size actual facts⟩

private theorem exit_of_return {globals : List Type} (ctx : ScopedDraft globals)
    {code : program} {start : state} {xi : ExternalCalls} {fn : function} {m : mem}
    {d : ScalarDecl} {x : d.Value} {limit steps : Nat} {v : val}
    (begins : initial_state code start)
    (initial : initial_state code (.Callstate (.Internal fn) [] .Kstop m))
    (signed : d = .integer (.fixed .s32)) (obs : ScalarResult d (d.observe x) v)
    (run : Silent xi (globalenv code) steps (.Callstate (.Internal fn) [] .Kstop m)
      (.Returnstate v .Kstop m)) (cap : steps ≤ limit) :
    let z : Int := cast (congrArg ScalarDecl.Value signed) x
    IntegerModel.InRange .s32 z ∧ Total xi (globalenv code) start (Exit ctx z limit start) := by
  obtain ⟨range,rfl⟩ := signedValue signed obs
  exact ⟨range,exit_of_run ctx begins initial
    ((CExpr.ComputesScalar.Run.ofSilent run).relax cap (Nat.le_refl _))⟩

end CProgram.ClosedExpressions

namespace CProgram.ScalarRegistry
open ClosedExpressions
variable {p : CProgram.{u}}
variable {α : Type} [IsCType α] {term : CExpr DraftCtx α} {body : CFunc.Body.{u} [] term}
    {n : Nat} {dt dm : Nat → Nat} {cost : SourceCosts}

def result (_path : body.Chain n dt dm (@cost)) (signed : body.decl = .integer (.fixed .s32))
    (i : body.inputs) : Int :=
  cast (congrArg ScalarDecl.Value signed) (body.value i)

/-- A pure execution supports every sound additional target rule for
silent runs. The source requirements are fixed inside the derivation. -/
theorem execution (h : p.ScalarRegistry) (path : body.Chain n dt dm (@cost))
    (entry : programFindFunc p p.main = some path.definition)
    (signed : body.decl = .integer (.fixed .s32))
    {globals} (ctx : ScopedDraft globals) (i : body.inputs) (xi : ExternalCalls)
    {start : state} (begins : initial_state h.linked start) :
    IntegerModel.InRange .s32 (result path signed i) ∧
    Total xi (globalenv h.linked) start (Exit ctx (result path signed i) (body.tests + (2 + 6*n)) start) := by
  obtain ⟨m,initial⟩ := h.initialized path entry signed
  obtain ⟨_,bound,_,obs,run⟩ := path.run (h.links path entry) i xi .Kstop m
  exact exit_of_return ctx begins initial signed obs run (Nat.add_le_add_right bound _)

end CProgram.ScalarRegistry

namespace CProgram.ClosedExpressions
variable {p : CProgram.{u}} {e : CExpr DraftCtx CInt32Type} {b : CFunc.Body.{u} [] e}

def Outcome (h : p.ClosedExpressions b) (i : b.inputs) :=
  Exit b.context (h.result i) (b.tests + 2)

/-- A closed program starts at the registered slot, including a nonzero
slot in a later module. It returns the selected expression
directly after evaluating its guard tests. -/
theorem execution (h : p.ClosedExpressions b) (i : b.inputs) (xi : ExternalCalls)
    {start : state} (begins : initial_state h.linked start) :
    IntegerModel.InRange .s32 (h.result i) ∧
    Total xi (globalenv h.linked) start (h.Outcome i start) := by
  exact h.registry.execution (CFunc.Body.Chain.base (body := b)) h.entry h.signed b.context i xi begins

open CompCert4Lean.Common.Smallstep (starN)

/-- Program delivery relates all declared positions to their exact function
bodies, including non-entry functions whose return types need not be I32. -/
structure Implements (h : p.ClosedExpressions b) (code : program) : Prop where
  source : ProgramMeetsSpec p
  exactCode : code = h.linked
  unique : ((image code).prog_defs.map Prod.fst).Nodup
  installed : ∀ {slot : Nat} {α : Type} [IsCType α] {params : CVarScope []}
      {proto : CFunctionType params false α} {term : CExpr DraftCtx α}
      {body : CFunc.Body.{u} [] term},
    programFindFunc p slot = some (mkFuncWithBody proto body) →
    body.decl.type = α ∧
    Resolves (globalenv code) empty_env (poolId 0 slot) (.Internal body.closedFunction) []
      (scalarExprType body.decl) ∧
    ∀ i xi k m, ∃ n, n ≤ body.tests ∧ ∃ v,
      ScalarResult body.decl (body.decl.observe (body.value i)) v ∧
      Silent xi (globalenv code) (n + 2) (.Callstate (.Internal body.closedFunction) [] k m)
        (.Returnstate v (call_cont k) m)
  entry : ∃ m, initial_state code (.Callstate (.Internal b.closedFunction) [] .Kstop m)
  runs : ∀ i xi start, initial_state code start →
    IntegerModel.InRange .s32 (h.result i) ∧ Total xi (globalenv code) start (h.Outcome i start)

/-- Only the source construction is required to obtain the linked image. -/
def deliver (h : p.ClosedExpressions b) : {code : program // h.Implements code} := by
  refine ⟨h.linked,h.spec,rfl,h.distinct,?_,h.initialized,fun i xi _ => h.execution i xi⟩
  intro slot α inst params proto term body found
  exact ⟨body.decl_type,h.resolves found,fun i xi k m => body.closedReturns i xi _ k m⟩

private theorem exit_iff {globals : List Type} {ctx : ScopedDraft globals}
    {code : program} {result : Int} {limit peak : Nat} {xi : ExternalCalls}
    (initial : ∃ s, initial_state code s)
    (runs : ∀ start, initial_state code start →
      Total xi (globalenv code) start (ExitAt ctx result limit peak start)) (tr r) :
    (∃ s n last, initial_state code s ∧
      starN (step1 xi) (globalenv code) n s tr last ∧ final_state last r) ↔
    tr = E0 ∧ r = word result := by
  constructor
  · rintro ⟨s,n,last,start,path,done⟩
    have all := runs s start
    obtain ⟨_,_,_,rfl,final,quiet,_⟩ :=
      all.all_returns (fun _ _ post => ⟨_,post.1⟩) path done
    refine ⟨quiet,?_⟩
    cases done
    cases final
    rfl
  · rintro ⟨rfl,rfl⟩
    obtain ⟨m,start⟩ := initial
    obtain ⟨xs,last,run,done,quiet,_⟩ := (runs _ start).execution
    rw [quiet] at run
    exact ⟨_,_,_,start,run,done⟩

/-- The actual Clight relation admits exactly the promised observable
outcome from startup. Existence uses progress, and the reverse direction
considers every terminating execution regardless of its length. -/
theorem Implements.returns_iff {h : p.ClosedExpressions b} {code : program}
    (checked : h.Implements code) (i : b.inputs) (xi : ExternalCalls) (tr r) :
    (∃ s n last, initial_state code s ∧
      starN (step1 xi) (globalenv code) n s tr last ∧ final_state last r) ↔
    tr = E0 ∧ r = word (h.result i) := by
  obtain ⟨_,start⟩ := checked.entry
  exact exit_iff (ctx := b.context) (limit := b.tests + 2) (peak := 0) ⟨_,start⟩ (fun s begins => (checked.runs i xi s begins).2) tr r

namespace PreparedCall
variable {α : Type} [IsCType α] {term : CExpr DraftCtx α}
    {ctx : ScopedDraft ((programFuncs p).map CFunc.signature)}
    {slot : Nat} {body : CFunc.Body.{u} [] term} {h : p.ClosedExpressions b}
    (c : h.PreparedCall ctx slot body) (size : body.inputs → Nat) (extras : Rules ctx.rs)
    [SupportsPure extras ctx.store]

private def bound (body : CFunc.Body [] term) :=
  Resource.costs ⟨fun _ => body.tests + 2⟩ CResource.zero CResource.zero

/-- Supply the registered implementation's execution to the general
call theorem. A client need not postulate the result of the callee. -/
private theorem returns (i : body.inputs) (xi : ExternalCalls) (g : genv) (m : mem) :
    Returns (required extras) (withExtras (bound body) ctx.store) (size i) xi g
      (.Internal body.closedFunction) [] m
      (fun tr v after => tr = E0 ∧ after = m ∧
        ScalarResult body.decl (body.decl.observe (body.value i)) v) := by
  intro k same
  obtain ⟨n,cap,v,obs,run⟩ := body.closedReturns i xi g k m
  rw [same] at run
  have base : standard.Guarantees (bound body) (size i) xi g _ (Resource.Pure _ _ _) :=
    (pure_steps run).weaken fun _ _ proof => ⟨proof,standard_iff.mpr
      (proof.budget.relax (Nat.add_le_add_right cap 2) (Nat.le_refl _) (Nat.le_refl _))⟩
  apply Total.weaken (include_context (ctx := ctx) (extras := extras) base)
  exact fun _ _ proof => ⟨⟨_,m,proof.1.result,proof.1.silent,rfl,obs⟩,proof.2⟩

variable (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by
  exact standard_tick)

/-- Dispatch through the registry's positional identifier. Slot zero is
free for the result since all its declarations are globals. -/
def assign :
    Certified (invocationContext ctx extras ctx.store) extras (invocation c.found)
      (fun src code => src = invocation c.found ∧
        code = body.callStatement slot)
      size (fun _ _ ge e _ _ => Resolves ge e (poolId 0 slot) (.Internal body.closedFunction)
        [] (scalarExprType body.decl))
      (scalarPost body.decl body.value (tempId 0)) := by
  let args : Arguments ctx extras size .nil := .nil
  let f := mkFuncWithBody (params := .nil) .mk body
  let ref := (binding c.found).ref
  have sig := (binding c.found).signature_eq c.found
  have source : args.source (d := body.decl) f ref sig = invocation c.found := by
    unfold Arguments.source invocation
    congr 1
    funext j
    exact Fin.elim0 j
  have named : MapsSlot (fun j => some (poolId 0 j)) ref.toNat (poolId 0 slot) :=
    ⟨rfl,fun _ same => poolId_injective (Option.some.inj same)⟩
  let compiled := certifyCallIn (d := body.decl) ctx extras size _ f _ (tempId 0) ref sig args
    (by rw [source]; exact c.resources) c.accounted (.Internal body.closedFunction)
    named body.closedSignature (bound body) ctx.store (fun _ _ _ vs _ => vs = [])
    (fun i _ m tr v after => tr = E0 ∧ after = m ∧
      ScalarResult body.decl (body.decl.observe (body.value i)) v)
    (fun _ => tick _) (by rintro i xi ge _ m rfl; exact returns size extras i xi ge m)
    (fun _ _ _ _ _ _ out => scalar_result out.2.2)
  refine ⟨c.resources.transfer rfl,compiled.code,compiled.bounds,⟨rfl,rfl⟩,?_⟩
  intro i xi ge fn k e le m linked
  apply Total.weaken (compiled.execute i xi ge fn k e le m
    ⟨linked,trivial,fun _ _ _ _ ev => ev.2.2.2⟩)
  rintro xs last ⟨⟨le',after,done,_,_,_,_,tr,x,⟨rfl,rfl,rfl,rfl⟩,_,⟨rfl,rfl,obs⟩,quiet,rfl⟩,limits⟩
  exact ⟨⟨_,_,done,quiet,rfl,_,obs,rfl⟩,limits⟩

/-- Linkage and a real initial memory are obtained from the existing
registry. The result holds for every input and matching caller state. -/
theorem covered : (c.assign size extras tick).Covered := by
  refine ⟨body.admitted.1,fun _ => ?_⟩
  obtain ⟨m,_⟩ := h.initialized
  exact ⟨Main.noProviders,globalenv h.linked,empty_env,create_undef_temps [],m,h.resolves c.found⟩

/-- Stronger accepted source bounds and additional target resources
leave the entire delivered statement unchanged. -/
theorem same_code {other : ScopedDraft ((programFuncs p).map CFunc.signature)}
    (next : h.PreparedCall other slot body) (more : Rules other.rs)
    [SupportsPure more other.store]
    (unit : ∀ n, Tick (required more) (withExtras oneStepCosts other.store) n := by
      exact standard_tick) :
    (c.covered size extras tick).deliver.val = (next.covered size more unit).deliver.val := rfl

/-- The delivered statement calls the function in this very image.
Dispatch and resumption add two Clight steps to the callee's bound. -/
theorem execution (i : body.inputs) (xi : ExternalCalls) (fn : function) (k : cont)
    (le : temp_env) (m : mem) :
    let start := state.State fn (c.covered size extras tick).deliver.val k empty_env le m
    Total xi (globalenv h.linked) start fun xs last =>
      (∃ v, ScalarResult body.decl (body.decl.observe (body.value i)) v ∧
        last = .State fn .Sskip k empty_env (PTree.set (tempId 0) v le) m) ∧
      events xs = E0 ∧ Budget start xs last (body.tests + 4) 0 0 ∧
      extras.Holds (invocationContext ctx extras ctx.store).store (size i) start xs last := by
  intro start
  have run := (c.assign size extras tick).guarantees i xi _ fn k empty_env le m (h.resolves c.found)
  apply Total.weaken run
  rintro xs last ⟨⟨_,_,done,quiet,rfl,v,obs,rfl⟩,budget,extra⟩
  refine ⟨⟨_,obs,done⟩,quiet,budget.relax ?_ (Nat.le_refl _) (Nat.le_refl _),extra⟩
  change 1 + (body.tests + 2 + 1) ≤ _
  omega

/-- The source activation suffices to obtain the function for any
supported scalar result. Only the program entry needs signed I32. -/
def returning (c : h.PreparedCall ctx slot body) (ready : c.Returning) :
    {fn : function //
      (c.store ready).Executable ∧ (c.store ready).linkedIn p ∧
      Clight.type_of_fundef (.Internal fn) = .Tfunction [] (scalarExprType body.decl) cc_default ∧
      ∀ i xi k m, ∃ n, n ≤ body.tests ∧ ∃ v, ScalarResult body.decl (body.decl.observe (body.value i)) v ∧
        Silent xi (globalenv h.linked) (n + 8) (.Callstate (.Internal fn) [] k m)
          (.Returnstate v (call_cont k) m)} :=
  ⟨body.callerFunction slot,.caller,c.found,rfl,(c.route ready).run ⟨h.resolves c.found,True.intro⟩⟩

theorem returning_eq (c : h.PreparedCall ctx slot body) (ready : c.Returning)
    (size : body.inputs → Nat) (extra : Rules ctx.rs) [SupportsPure extra ctx.store]
    (unit : ∀ n, Tick (required extra) (withExtras oneStepCosts ctx.store) n := by exact standard_tick) :
    (c.returning ready).val.fn_body = .Ssequence (c.covered size extra unit).deliver.val
      (.Sreturn (some (.Etempvar (tempId 0) (scalarExprType body.decl)))) := rfl

namespace Entry
variable {c : h.PreparedCall ctx slot body}

/-- The stored caller uses the very statement delivered for the
standalone invocation. Its result temporary is local to the caller. -/
def fn (a : c.Entry) := (c.returning a.ready).val

theorem statement_eq (a : c.Entry) (size : body.inputs → Nat)
    (extra : Rules ctx.rs) [SupportsPure extra ctx.store]
    (unit : ∀ n, Tick (required extra) (withExtras oneStepCosts ctx.store) n := by exact standard_tick) :
    a.fn.fn_body = .Ssequence (c.covered size extra unit).deliver.val
      (.Sreturn (some (.Etempvar (tempId 0) (scalarExprType body.decl)))) :=
  c.returning_eq a.ready size extra unit

def linked (a : c.Entry) : program := a.registry.linked

theorem distinct (a : c.Entry) :
    ((image a.linked).prog_defs.map Prod.fst).Nodup := a.registry.distinct

/-- Appending the caller preserves each implementation at its original
global identifier. This also covers functions of other scalar types. -/
theorem resolves (a : c.Entry) {j : Nat} {β : Type} [IsCType β] {params : CVarScope []}
    {proto : CFunctionType params false β} {src : CExpr DraftCtx β}
    {target : CFunc.Body.{u} [] src} (found : programFindFunc p j = some (mkFuncWithBody proto target)) :
    Resolves (globalenv a.linked) empty_env (poolId 0 j) (.Internal target.closedFunction) []
      (scalarExprType target.decl) :=
  resolvesFunction a.distinct (a.registry.atSlot (c.preserved a.ready found)) target.closedSignature

theorem initialized (a : c.Entry) :
    ∃ m, initial_state a.linked (.Callstate (.Internal a.fn) [] .Kstop m) :=
  a.registry.initialized (c.route a.ready) (c.installed a.ready) a.signed

theorem execution (a : c.Entry) (i : body.inputs) (xi : ExternalCalls)
    {start : state} (begins : initial_state a.linked start) :
    IntegerModel.InRange .s32 (a.result i) ∧
    Total xi (globalenv a.linked) start (Exit ctx (a.result i) (body.tests + 8) start) := by
  exact a.registry.execution (c.route a.ready) (c.installed a.ready) a.signed ctx i xi begins

structure Implements (a : c.Entry) (code : program) : Prop where
  source : ProgramMeetsSpec (c.extend a.ready)
  exactCode : code = a.linked
  unique : ((image code).prog_defs.map Prod.fst).Nodup
  callee : Resolves (globalenv code) empty_env (poolId 0 slot) (.Internal body.closedFunction) []
    (scalarExprType body.decl)
  entry : ∃ m, initial_state code (.Callstate (.Internal a.fn) [] .Kstop m)
  runs : ∀ i xi start, initial_state code start →
    IntegerModel.InRange .s32 (a.result i) ∧
    Total xi (globalenv code) start (Exit ctx (a.result i) (body.tests + 8) start)

def deliver (a : c.Entry) : {code : program // a.Implements code} :=
  ⟨a.linked,a.spec,rfl,a.distinct,a.resolves c.found,a.initialized,fun i xi _ => a.execution i xi⟩

/-- Restricting the caller's resources can prevent admission. When
both entries exist, the entire linked program remains identical. -/
theorem same_code (a : c.Entry) {other : ScopedDraft ((programFuncs p).map CFunc.signature)}
    {next : h.PreparedCall other slot body} (d : next.Entry) :
    a.deliver.val = d.deliver.val := by
  have eq : a.registry.definitions = d.registry.definitions :=
    (h.registry.append_eq (c.route a.ready) a.registry).trans
      (h.registry.append_eq (next.route d.ready) d.registry).symm
  change a.registry.linked = d.registry.linked
  unfold ScalarRegistry.linked FunctionRegistry.assemble
  unfold ScalarRegistry.definitions at eq
  rw [eq]
  rfl

theorem Implements.returns_iff {a : c.Entry} {code : program}
    (checked : a.Implements code) (i : body.inputs) (xi : ExternalCalls) (tr r) :
    (∃ s n last, initial_state code s ∧
      starN (step1 xi) (globalenv code) n s tr last ∧ final_state last r) ↔
    tr = E0 ∧ r = word (a.result i) := by
  obtain ⟨_,start⟩ := checked.entry
  exact exit_iff ⟨_,start⟩ (fun s begins => (checked.runs i xi s begins).2) tr r

end Entry

end PreparedCall

end CProgram.ClosedExpressions

namespace CProgram.ScalarRegistry
open ClosedExpressions
open CompCert4Lean.Common.Smallstep (starN)
variable {p : CProgram.{u}}
variable {α : Type} [IsCType α] {term : CExpr DraftCtx α} {body : CFunc.Body.{u} [] term}
    {n : Nat} {dt dm : Nat → Nat} {cost : SourceCosts}

structure Implements (h : p.ScalarRegistry) (path : body.Chain n dt dm (@cost))
    (signed : body.decl = .integer (.fixed .s32)) (code : program) : Prop where
  source : ProgramMeetsSpec p
  main : programFindFunc p p.main = some path.definition
  exactCode : code = h.linked
  unique : ((image code).prog_defs.map Prod.fst).Nodup
  links : path.Links (globalenv code)
  entry : ∃ m, initial_state code (.Callstate (.Internal path.fn) [] .Kstop m)
  runs : ∀ {globals} (ctx : ScopedDraft globals) i xi start, initial_state code start →
    IntegerModel.InRange .s32 (result path signed i) ∧
    Total xi (globalenv code) start (Exit ctx (result path signed i) (body.tests + (2 + 6*n)) start)

/-- A proof of source admission and the entry selection suffice for
delivery. The library determines the image and all linked implementations. -/
def deliver (h : p.ScalarRegistry) (path : body.Chain n dt dm (@cost))
    (main : programFindFunc p p.main = some path.definition := by rfl)
    (signed : body.decl = .integer (.fixed .s32) := by rfl) :
    {code : program // h.Implements path signed code} :=
  ⟨h.linked,h.spec,main,rfl,h.distinct,h.links path main,h.initialized path main signed,
    fun ctx i xi _ => h.execution path main signed ctx i xi⟩

theorem Implements.returns_iff {h : p.ScalarRegistry} {path : body.Chain n dt dm (@cost)}
    {signed : body.decl = .integer (.fixed .s32)} {code : program}
    (checked : h.Implements path signed code) (i : body.inputs) (xi : ExternalCalls) (tr r) :
    (∃ s steps last, initial_state code s ∧
      starN (step1 xi) (globalenv code) steps s tr last ∧ final_state last r) ↔
    tr = E0 ∧ r = word (result path signed i) := by
  obtain ⟨_,start⟩ := checked.entry
  exact exit_iff ⟨_,start⟩ (fun s begins => (checked.runs body.context i xi s begins).2) tr r

section
variable {globals} {ctx : ScopedDraft globals} {I : Type u} {x : I → Int}
    {source : CExpr (ScopedDraft globals) CInt32Type}
    {proof : CExpr.ComputesInt ctx .s32 x source}

structure ImplementsInteger (h : p.ScalarRegistry) (ready : proof.Prepared) (code : program) : Prop where
  spec : ProgramMeetsSpec p
  main : programFindFunc p p.main = some (.withComputed proof ready)
  exactCode : code = h.linked
  unique : ((image code).prog_defs.map Prod.fst).Nodup
  links : proof.Links (globalenv code)
  entry : ∃ m, initial_state code (.Callstate (.Internal ready.fn) [] .Kstop m)
  runs : ∀ i xi start, initial_state code start →
    IntegerModel.InRange .s32 (x i) ∧
    Total xi (globalenv code) start (ExitAt ctx (x i) (proof.steps + 2) proof.peak start)

/-- A checked return and a source registry select both the program and
the result. Clients have no target proof or cost parameters. -/
def deliverInteger (h : p.ScalarRegistry) (ready : proof.Prepared)
    (main : programFindFunc p p.main = some (.withComputed proof ready) := by rfl) :
    {code : program // h.ImplementsInteger ready code} := by
  obtain ⟨resolved,links,runAt⟩ := h.computedAt ready _ main
  have entry : ∃ m, initial_state h.linked (.Callstate (.Internal ready.fn) [] .Kstop m) :=
    h.startup resolved
  refine ⟨h.linked,h.spec,main,rfl,h.distinct,links,entry,?_⟩
  intro i xi start begins
  obtain ⟨m,initial⟩ := entry
  obtain ⟨v,_,obs,run⟩ := runAt i xi .Kstop m
  have range : IntegerModel.InRange .s32 (x i) := obs.1
  rw [obs.2.1] at run
  exact ⟨range,exit_of_run ctx begins initial run⟩

/-- Exact export criterion for extending this registry with a signed
integer entry. The source side mentions no Clight program or target bound.
Proof irrelevance fixes the delivered program even if the witnesses differ. -/
theorem integerDelivery_iff (h : p.ScalarRegistry) (tree : CExpr.ComputesInt ctx .s32 x source)
    (scope : globals.length ≤ (programFuncs p).length) :
    (∃ (ready : tree.Prepared) (checked : (p.addEntry (.withComputed tree ready)).ScalarRegistry)
      (code : program), checked.ImplementsInteger ready code ∧
        ∀ other, checked.ImplementsInteger ready other → other = code) ↔
    Nonempty I ∧ CExpr.ResourceProof (ctx.forActivation 0) source ∧ tree.Accounted ∧ tree.Linked p ∧
      p.requiresCost ⟨fun n => max (programWorstTime p n) (CFunc.returnWork source n)⟩
        ⟨fun n => max (programWorstMem p n) (exprMemFn source n)⟩ := by
  refine Iff.trans ?_ (h.computedAdmission tree scope)
  constructor
  · rintro ⟨ready,checked,_⟩
    exact ⟨ready,checked⟩
  · rintro ⟨ready,checked⟩
    let delivered := checked.deliverInteger ready (installed _ _)
    exact ⟨ready,checked,delivered.val,delivered.property,
      fun _ ok => ok.exactCode.trans delivered.property.exactCode.symm⟩

/-- For a caller built over this registry, once linkage and the whole
program budget follow from preparation, the remaining criterion for unique
delivery is exactly the local source contract. -/
theorem integerDelivery_prepared (h : p.ScalarRegistry)
    {ctx : ScopedDraft ((programFuncs p).map CFunc.signature)} {e}
    (tree : CExpr.ComputesInt ctx .s32 x e)
    (extend : ∀ ready : tree.Prepared, (p.addEntry (.withComputed tree ready)).ScalarRegistry) :
    (∃ (ready : tree.Prepared) (checked : (p.addEntry (.withComputed tree ready)).ScalarRegistry)
      (code : program), checked.ImplementsInteger ready code ∧
        ∀ other, checked.ImplementsInteger ready other → other = code) ↔ tree.Prepared := by
  have scope : ((programFuncs p).map CFunc.signature).length ≤ (programFuncs p).length :=
    Nat.le_of_eq (List.length_map _)
  exact (h.integerDelivery_iff tree scope).trans ((h.computedAdmission tree scope).symm.trans
    ⟨fun ⟨ready,_⟩ => ready,fun ready => ⟨ready,extend ready⟩⟩)

theorem ImplementsInteger.returns_iff {h : p.ScalarRegistry} {ready : proof.Prepared} {code : program}
    (checked : h.ImplementsInteger ready code) (i : I) (xi : ExternalCalls) (tr r) :
    (∃ s steps last, initial_state code s ∧
      starN (step1 xi) (globalenv code) steps s tr last ∧ final_state last r) ↔
    tr = E0 ∧ r = word (x i) := by
  obtain ⟨_,start⟩ := checked.entry
  exact exit_iff ⟨_,start⟩ (fun s begins => (checked.runs i xi s begins).2) tr r

end
end CProgram.ScalarRegistry

end LeanC
