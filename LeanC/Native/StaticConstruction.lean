import LeanC.Native.HeapAssignment
import LeanC.Native.EffectfulBranch
import LeanC.Native.CallResources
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
