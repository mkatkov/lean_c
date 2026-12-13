import LeanC.Native.HeapAssignment
import LeanC.Native.EffectfulBranch
import LeanC.Native.CallResources
import LeanC.Native.ArrayElement
import LeanC.Native.Coverage
import LeanC.Native.StaticPool
import LeanC.Native.IntegerCall
import LeanC.Native.ScalarStorage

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
  | _, .cell pick => expr.Ecast (indexCode id lit.source pick) (intType .s32)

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

/-- Each registry entry retains either its covered expression assignment
or its complete returning sequence with a verified one-function image. -/
theorem ProgramMeetsSpec.body_lowering {p : CProgram.{v}} (spec : ProgramMeetsSpec p)
    {slot : Nat} {f : CFunc.{v}} (found : programFindFunc p slot = some f) :
    f.ExpressionLowering ∨ f.StepsLowering := by
  cases spec.definition found with
  | defined => exact .inl (CFunc.Body.lowering _ _)
  | @steps lit update observe body need ready =>
    exact .inr ⟨lit,update,observe,body,need,ready,rfl,
      fun n => ⟨CFunc.usage_fits _ n,Copy.body_costs body n⟩,Copy.correct ready⟩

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

/-- Control flow needs a destination in the current frame. -/
private def assignedFunction (b : CFunc.Body [] e) : function :=
  let ty := scalarExprType b.decl
  Main.returning ty [(tempId 0,ty)]
    (.Ssequence b.assignment (.Sreturn (some (.Etempvar (tempId 0) ty))))

private theorem assignedReturns (b : CFunc.Body [] e) (i : b.inputs)
    (xi : ExternalCalls) (ge : genv) (k : cont) (m : mem) :
    ∃ n, n ≤ b.tests ∧ ∃ v : val, ScalarResult b.decl (b.decl.observe (b.value i)) v ∧
      Silent xi ge (n + 5) (.Callstate (.Internal b.assignedFunction) [] k m)
        (.Returnstate v (call_cont k) m) := by
  obtain ⟨n,bound,v,observed,steps⟩ := b.execution i
  let ty := scalarExprType b.decl
  let le := create_undef_temps [(tempId 0,ty)]
  let ret := statement.Sreturn (some (.Etempvar (tempId 0) ty))
  have init : IntegerMatches ((b.bindings i).inScope []) le := by
    intro j kind x found
    exact (Nat.not_lt_zero _ (IntegerBindings.inScope_slot found).1).elim
  have run := steps init xi ge b.assignedFunction (.Kseq ret k) empty_env m
  have cast : Cop.sem_cast v ty ty m = some v := by
    obtain ⟨_,range,rfl⟩ := scalar_result observed
    have eq := scalar_cast b.decl range m
    rw [scalar_unqualified] at eq
    exact eq
  refine ⟨n,bound,v,observed,.next (Main.enterReturning ge _ _ _ m xi) rfl
    (.next (Main.begin_sequence xi ge _ _ _ _ _ _ _) rfl (Control.join (i := n+1) (j := 2) run ?_))⟩
  exact .next (Main.resume_sequence xi ge _ _ _ _ _ _) rfl
    (.next (Main.return_value b.assignedFunction (temp_exact ty (PTree.gss _ _ _)) cast xi) rfl (.done _))

private abbrev noArgs {I : Type u} : I → IntegerCall.ParamValues [] :=
  fun _ j => Fin.elim0 j

/-- A checked scalar uses the same certified return as an ordinary call
with no arguments. Control bodies retain their proved assignment. -/
def closedFunction (b : CFunc.Body [] e) : function :=
  match b with
  | .scalar (ctx := ctx) (a := a) h =>
    (IntegerCall.deliverScalar (limits := ctx) (vs := noArgs) a.inScope ⟨h.resources,h.domain⟩).val
  | _ => b.assignedFunction

/-- Equality of the entire Clight function, including its frame. -/
theorem closedScalar {I : Type u} {d : ScalarDecl} {vs : I → IntegerCall.ParamValues []}
    {out : I → d.Value} {ctx : DraftCtx} (a : IntegerCall.ScalarBodyFor [] d vs out)
    (h : a.Prepared ctx.forReturn) :
    (CFunc.Body.scalar h).closedFunction = (IntegerCall.deliverScalar a h).val := rfl

theorem closedSignature (b : CFunc.Body [] e) :
    Clight.type_of_fundef (.Internal b.closedFunction) =
      .Tfunction [] (scalarExprType b.decl) cc_default := by
  cases b <;> rfl

/-- Entry and return take two steps. Control adds the sequence and
assignment, in addition to the tests actually executed. -/
def returnSteps (b : CFunc.Body [] e) : Nat :=
  match b with
  | .scalar _ => 2
  | _ => 5

theorem closedReturns (b : CFunc.Body [] e) (i : b.inputs)
    (xi : ExternalCalls) (ge : genv) (k : cont) (m : mem) :
    ∃ n, n ≤ b.tests ∧ ∃ v : val, ScalarResult b.decl (b.decl.observe (b.value i)) v ∧
      Silent xi ge (n + b.returnSteps) (.Callstate (.Internal b.closedFunction) [] k m)
        (.Returnstate v (call_cont k) m) := by
  cases b with
  | integer h => exact (CFunc.Body.integer h).assignedReturns i xi ge k m
  | floating h => exact (CFunc.Body.floating h).assignedReturns i xi ge k m
  | @scalar _ _ d _ _ a h =>
    obtain ⟨v,observed,read,cast⟩ := IntegerCall.scalarReturnAt (vs := noArgs) (g := ge)
      (e := empty_env) (le := create_undef_temps []) (m := m) a.inScope i (by
        intro _ _ _ found
        cases found)
    exact ⟨0,Nat.le_refl _,v,observed,
      .next (Main.enterReturning ge _ _ _ m xi) rfl
        (.next (Main.return_value (CFunc.Body.scalar h).closedFunction read cast xi) rfl (.done _))⟩

end CFunc.Body

def CFunc.ClosedExpression.function {f : CFunc} (closed : f.ClosedExpression) : function := by
  cases f with
  | @withBody _ _ ts _ _ _ body =>
    change ts = [] at closed
    subst ts
    exact body.closedFunction
  | withSteps | measured | leaf => exact False.elim closed

namespace CProgram.ClosedExpressions
variable {p : CProgram.{u}} {e : CExpr DraftCtx CInt32Type} {b : CFunc.Body.{u} [] e}

/-- The expression temporary occupies slot zero. Global identifiers use
the same positional map as literal pools, one per registry position. -/
def definitions (h : p.ClosedExpressions b) : List (ident × globdef Clight.fundef Ctypes.type) :=
  List.ofFn fun j : Fin (programFuncs p).length =>
    (poolId 0 j, .Gfun (.Internal (h.bodies _ (List.get_mem (programFuncs p) j)).function))

def linked (h : p.ClosedExpressions b) : program :=
  ⟨h.definitions,h.definitions.map Prod.fst,poolId 0 p.main,[],PTree.empty _,rfl⟩

theorem distinct (h : p.ClosedExpressions b) :
    ((image h.linked).prog_defs.map Prod.fst).Nodup := by
  change (h.definitions.map Prod.fst).Nodup
  simp only [definitions,List.map_ofFn,Function.comp_def]
  apply List.nodup_iff_eq_of_getElem_eq.mpr
  intro i j hi hj same
  rw [List.getElem_ofFn hi,List.getElem_ofFn hj] at same
  exact poolId_injective same

theorem atSlot (h : p.ClosedExpressions b) {slot : Nat} {f : CFunc.{u}}
    (found : programFindFunc p slot = some f) :
    (poolId 0 slot,.Gfun (.Internal (h.bodies f (List.mem_of_getElem? found)).function)) ∈
      (image h.linked).prog_defs := by
  obtain ⟨lt,rfl⟩ := List.getElem?_eq_some_iff.mp found
  exact List.mem_ofFn.mpr ⟨⟨slot,lt⟩,rfl⟩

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
  obtain ⟨m,init⟩ := init_exists h.linked (by
    intro id v member
    change (id,.Gvar v) ∈ h.definitions at member
    obtain ⟨j,eq⟩ := List.mem_ofFn.mp member
    cases eq)
  obtain ⟨sig,_,block,symbol,found⟩ := h.resolves h.entry
  rw [Genv.find_funct_find_funct_ptr _ _ _ _] at found
  rw [h.signed] at sig
  exact ⟨m,.intro block _ _ init symbol found sig⟩

private theorem signedValue {d : ScalarDecl} {x : d.Value} {v}
    (signed : d = .integer (.fixed .s32)) (obs : ScalarResult d (d.observe x) v) :
    let z : Int := cast (congrArg ScalarDecl.Value signed) x
    IntegerModel.InRange .s32 z ∧ v = represent z := by
  subst d
  exact ⟨obs.1,obs.2.1⟩

def Outcome (h : p.ClosedExpressions b) (i : b.inputs) (start : state)
    (xs : History) (last : state) : Prop :=
  final_state last (word (h.result i)) ∧ events xs = E0 ∧ memoryOf last = memoryOf start ∧
  (∀ x ∈ xs, memoryOf x.2 = memoryOf start) ∧
  Budget start xs last (b.tests + b.returnSteps) 0 0 ∧
  ∀ n (extras : Rules b.context.rs) [SupportsPure extras b.context.store],
    extras.Holds b.context.store n start xs last

/-- A closed program starts at the registered slot, including a nonzero
slot in a later module. It returns the checked result directly
or through the temporary that holds the selected control result. -/
theorem execution (h : p.ClosedExpressions b) (i : b.inputs) (xi : ExternalCalls)
    {start : state} (begins : initial_state h.linked start) :
    IntegerModel.InRange .s32 (h.result i) ∧
    Total xi (globalenv h.linked) start (h.Outcome i start) := by
  obtain ⟨m,initial⟩ := h.initialized
  cases Main.initial_unique initial begins
  obtain ⟨n,bound,v,obs,run⟩ := b.closedReturns i xi (globalenv h.linked) .Kstop m
  obtain ⟨range,rfl⟩ := signedValue h.signed obs
  refine ⟨range,?_⟩
  apply Total.weaken (Total.record (pure_steps run))
  rintro xs last ⟨actual,pure⟩
  refine ⟨?_,pure.silent,by rw [pure.result]; rfl,pure.unchanged,
    pure.budget.relax (Nat.add_le_add_right bound b.returnSteps) (Nat.le_refl _) (Nat.le_refl _),?_⟩
  · rw [pure.result]
    exact .intro _ _
  · intro size extras support
    exact support.sound size actual ⟨_,_,pure⟩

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
      Silent xi (globalenv code) (n + body.returnSteps) (.Callstate (.Internal body.closedFunction) [] k m)
        (.Returnstate v (call_cont k) m)
  entry : ∃ m, initial_state code (.Callstate (.Internal b.closedFunction) [] .Kstop m)
  runs : ∀ i xi start, initial_state code start →
    IntegerModel.InRange .s32 (h.result i) ∧ Total xi (globalenv code) start (h.Outcome i start)

/-- Only the source construction is required to obtain the linked image. -/
def deliver (h : p.ClosedExpressions b) : {code : program // h.Implements code} := by
  refine ⟨h.linked,h.spec,rfl,h.distinct,?_,h.initialized,fun i xi _ => h.execution i xi⟩
  intro slot α inst params proto term body found
  exact ⟨body.decl_type,h.resolves found,fun i xi k m => body.closedReturns i xi _ k m⟩

/-- The actual Clight relation admits exactly the promised observable
outcome from startup. Existence uses progress, and the reverse direction
considers every terminating execution regardless of its length. -/
theorem Implements.returns_iff {h : p.ClosedExpressions b} {code : program}
    (checked : h.Implements code) (i : b.inputs) (xi : ExternalCalls) (tr r) :
    (∃ s n last, initial_state code s ∧
      starN (step1 xi) (globalenv code) n s tr last ∧ final_state last r) ↔
    tr = E0 ∧ r = word (h.result i) := by
  constructor
  · rintro ⟨s,n,last,start,path,done⟩
    have all := (checked.runs i xi s start).2
    obtain ⟨_,_,_,rfl,final,quiet,_⟩ :=
      all.all_returns (fun _ _ post => ⟨_,post.1⟩) path done
    refine ⟨quiet,?_⟩
    cases done
    cases final
    rfl
  · rintro ⟨rfl,rfl⟩
    obtain ⟨m,start⟩ := checked.entry
    obtain ⟨xs,last,run,done,quiet,_⟩ := (checked.runs i xi _ start).2.execution
    rw [quiet] at run
    exact ⟨_,_,_,start,run,done⟩

namespace PreparedCall
variable {α : Type} [IsCType α] {term : CExpr DraftCtx α}
    {ctx : ScopedDraft ((programFuncs p).map CFunc.signature)}
    {slot : Nat} {body : CFunc.Body.{u} [] term} {h : p.ClosedExpressions b}
    (c : h.PreparedCall ctx slot body) (size : body.inputs → Nat) (extras : Rules ctx.rs)
    [SupportsPure extras ctx.store]

private def bound (body : CFunc.Body [] term) :=
  Resource.costs ⟨fun _ => body.tests + body.returnSteps⟩ CResource.zero CResource.zero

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
      (proof.budget.relax (Nat.add_le_add_right cap body.returnSteps) (Nat.le_refl _) (Nat.le_refl _))⟩
  apply Total.weaken (include_context (ctx := ctx) (extras := extras) base)
  exact fun _ _ proof => ⟨⟨_,m,proof.1.result,proof.1.silent,rfl,obs⟩,proof.2⟩

variable (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by
  exact standard_tick)

/-- Dispatch through the registry's positional identifier. Slot zero is
free for the result since all its declarations are globals. -/
def assign :
    Certified (invocationContext ctx extras ctx.store) extras (invocation c.found)
      (fun src code => src = invocation c.found ∧
        code = callCode (some (tempId 0)) (poolId 0 slot) [] (scalarExprType body.decl) [])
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
      events xs = E0 ∧ Budget start xs last (body.tests + body.returnSteps + 2) 0 0 ∧
      extras.Holds (invocationContext ctx extras ctx.store).store (size i) start xs last := by
  intro start
  have run := (c.assign size extras tick).guarantees i xi _ fn k empty_env le m (h.resolves c.found)
  apply Total.weaken run
  rintro xs last ⟨⟨_,_,done,quiet,rfl,v,obs,rfl⟩,budget,extra⟩
  refine ⟨⟨_,obs,done⟩,quiet,budget.relax ?_ (Nat.le_refl _) (Nat.le_refl _),extra⟩
  change 1 + (body.tests + body.returnSteps + 1) ≤ _
  omega

end PreparedCall

end CProgram.ClosedExpressions

end LeanC
