import LeanC.Native.StaticStorage
import LeanC.IntegerCall
import LeanC.Native.ParameterReturn
import LeanC.Native.TypedCall
import LeanC.Native.Coverage

namespace LeanC.Native.IntegerCall
open LeanC.Clight LeanC.Clight.IntegerModel
open LeanC.Native.Aggregate LeanC.Native.Resource LeanC.Native.Parameters
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend
open CompCert4Lean.Common.AST (ident cc_default)
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {I : Type u} {scope : List Type} {sz : CIntSize} {sg : Bool}
    {a : CExpr (ScopedDraft scope) (CIntType sz sg)} {tree : Control a}
    {k r : IntKind} {x y : I → Int} {bindings : I → IntegerBindings}
    {ctx : ScopedDraft scope} {callee : IntegerCall.Callee scope k r} {body : Body k r x y}

variable (size : I → Nat) (extras : Rules ctx.rs)

variable {ks : List IntKind} {vs : I → ParamValues ks} {limits : ScopedDraft (parameterTypes ks)}

/-- Parameter position, type and value stay together when building the
frame. The same positions index the checked body and its Clight variables. -/
def bindingsFor : {ks : List IntKind} → ParamValues ks → Nat → List Binding
  | [], _, _ => []
  | k :: ks, vals, start =>
    let head := vals ⟨0,by simp⟩
    ⟨tempId start,.integer (.fixed k),head.val,head.property⟩ ::
      bindingsFor (ks := ks) (fun i => vals i.succ) (start+1)

def localsFor : List IntKind → Nat → List (ident × Ctypes.type)
  | [], _ => []
  | k :: rest, start => (tempId start, intType k) :: localsFor rest (start+1)

def bytes (k : IntKind) := Heap.stride (.integer (.fixed k))

def parameterBytes (ks : List IntKind) := ks.foldr (fun k n => bytes k + n) 0

theorem formal_types (vals : ParamValues ks) (start : Nat) :
    formals (bindingsFor vals start) = localsFor ks start := by
  induction ks generalizing start with
  | nil => rfl
  | cons k ks ih =>
    exact congrArg (List.cons (tempId start,intType k))
      (ih (fun i => vals i.succ) (start+1))

theorem local_types (ks : List IntKind) (start : Nat) :
    (localsFor ks start).map Prod.snd = ks.map intType := by
  induction ks generalizing start with
  | nil => rfl
  | cons k ks ih => exact congrArg (List.cons (intType k)) (ih _)

private theorem local_names (ks : List IntKind) (start : Nat) :
    ((localsFor ks start).map Prod.fst).Nodup ∧
    ∀ n, tempId n ∈ (localsFor ks start).map Prod.fst → start ≤ n := by
  induction ks generalizing start with
  | nil => exact ⟨.nil,fun _ h => by cases h⟩
  | cons k ks ih =>
    obtain ⟨unique,later⟩ := ih (start+1)
    refine ⟨List.nodup_cons.mpr ⟨fun h => Nat.not_succ_le_self _ (later _ h),unique⟩,?_⟩
    intro n h
    rcases List.mem_cons.mp h with eq|mem
    · exact Nat.le_of_eq (tempId_injective eq).symm
    exact Nat.le_of_succ_le (later _ mem)

theorem local_bytes (g : genv) (ks : List IntKind) (start : Nat) :
    frameBytes g (localsFor ks start) = parameterBytes ks := by
  induction ks generalizing start with
  | nil => rfl
  | cons k ks ih =>
    simp only [localsFor,frameBytes,List.map_cons,List.sum_cons]
    have tail := ih (start+1)
    unfold frameBytes at tail
    rw [tail]
    cases k <;> rfl

def slot (j : Nat) (t : IntKind) := localPlace (tempId j) (intType t)

private theorem local_read {g : genv} {e : env} {m next : mem}
    {start j : Nat} {t : IntKind} {z : Int} {vals : ParamValues ks} {ps : List Binding}
    (bound : Bound g e ps m next) (inside : ∀ b ∈ bindingsFor vals start, b ∈ ps)
    (found : lookup vals start j = some (t,z)) :
    ExactValue g e (create_undef_temps []) next (slot j t) (intValue t z) := by
  induction ks generalizing start with
  | nil => cases found
  | cons k ks ih =>
    simp only [lookup] at found
    split at found
    · rename_i eq
      subst j
      cases Option.some.inj found
      exact bound.read (inside _ (.head _)) _
    exact ih (vals := fun i => vals i.succ)
      (fun _ h => inside _ (.tail _ h)) found

/-- Only the declaration list and the checked expression determine the code.
No domain value, size argument or evaluation proof is consulted. -/
def functionFor (b : BodyFor ks r vs y) : function :=
  ⟨intType r,cc_default,localsFor ks 0,[],[],
    .Sreturn (some (lowerIntegerWith slot b.term.tree))⟩

theorem signature (b : BodyFor ks r vs y) :
    type_of_fundef (.Internal (functionFor b)) = .Tfunction (ks.map intType) (intType r) cc_default := by
  change Ctypes.type.Tfunction ((localsFor ks 0).map Prod.snd) _ _ = _
  rw [local_types]
  rfl

/-- Any checked integer result may use any of its fixed-width parameters.
Entry binds all of them. Return frees them all and preserves every old block. -/
theorem returnsFor [Supports (frameHistory (parameterBytes ks)) extras ctx.store]
    (b : BodyFor ks r vs y) (i : I) (xi : ExternalCalls) (g : genv) (m : mem)
    (post : ReturnPost)
    (finish : ∀ after, Mem.unchanged_on (fun p _ => Mem.valid_block m p) m after →
      post E0 (intValue r (y i)) after) :
    Returns (required extras) (withExtras (costsFor (parameterBytes ks)) ctx.store) (size i) xi g
      (.Internal (functionFor b)) (actuals (bindingsFor (vs i) 0)) m post := by
  let ps := bindingsFor (vs i) 0
  have distinct : (ps.map Binding.id).Nodup := by
    rw [← names,formal_types]
    exact (local_names _ _).1
  obtain ⟨e,allocated,next,after,frame⟩ := frame_exists g m distinct
  have read := integer_exact_with (slot := slot) (b.evaluates i) (by intros; rfl)
    (fun _ _ _ found => local_read frame.bound (fun _ h => h) found)
  have cast : Cop.sem_cast (intValue r (y i)) (typeof (lowerIntegerWith slot b.term.tree))
      (intType r) next = some (intValue r (y i)) := by
    rw [lowerIntegerWith_type (by intros; rfl),IntegerTerm.tree_kind]
    have h := int_cast r r (b.evaluates i).range next
    rw [convert_preserves (show InRange r (y i) from (b.evaluates i).range)] at h
    exact h
  have amount : frameBytes g (formals ps) = parameterBytes ks := by
    rw [formal_types,local_bytes]
  have ret := frame.returns (ctx := ctx) (extras := extras) (ty := intType r)
    (out := intValue r (y i)) (post := post) amount read cast
    (finish _ frame.preserves) (size i) xi
  unfold returning at ret
  rw [formal_types] at ret
  exact ret

def fn (body : Body k r x y) := functionFor body

/-- The same source construction provides the declaration, code, parameter
layout, return proof and resource bounds. The caller can restrict which
callee inputs correspond to each caller input, including several outcomes
of an effectful argument. -/
def callFor {J : Type w} {inputs : J → ParamValues ks} {out : J → Int}
    (b : BodyFor ks r inputs out)
    (ready : Control.Prepared limits (.integer b.term) (fun i => lookup (inputs i) 0) out)
    (callee : CVarRef (ScopedDraft scope)
      (CFunctionType (parameters ks) false (IntegerDecl.fixed r).type))
    {source : CExpr (ScopedDraft scope) (IntegerDecl.fixed r).type}
    (resources : CExpr.ResourceProof ctx source)
    (as : Arguments ctx extras size (parameters ks))
    (allowed : I → J → Prop) {mapping : Nat → Option ident} (id dst : ident)
    (linked : MapsSlot mapping callee.toNat id)
    [Supports (frameHistory (parameterBytes ks)) extras ctx.store]
    (tick : ∀ i, Tick (required extras) (withExtras oneStepCosts ctx.store) (size i))
    (original : as.source (d := .integer (.fixed r)) (definition b ready) callee rfl = source := by rfl)
    (agree : as.types = ks.map intType := by rfl) :=
  certifyCallIn (d := .integer (.fixed r)) ctx extras size mapping (definition b ready)
    id dst callee rfl as (by rw [original]; exact resources) (.Internal (functionFor b)) linked
    (by rw [agree]; exact signature b) (costsFor (parameterBytes ks)) ctx.store
    (fun i _ _ args _ => ∃ j, allowed i j ∧ args = actuals (bindingsFor (inputs j) 0))
    (fun i args m tr v after =>
      tr = E0 ∧ Mem.unchanged_on (fun p _ => Mem.valid_block m p) m after ∧
      ∃ j, allowed i j ∧ args = actuals (bindingsFor (inputs j) 0) ∧ v = intValue r (out j))
    tick
    (by
      rintro i xi g _ m ⟨j,ok,rfl⟩
      exact returnsFor (ctx := ctx) (fun _ => size i) extras b j xi g m _
        (fun _ same => ⟨rfl,same,j,ok,rfl,rfl⟩))
    (by
      rintro _ _ _ _ _ _ ⟨_,_,j,_,_,rfl⟩
      exact ⟨_,(b.evaluates j).range,rfl⟩)

def symbols (key : Nat) (id : ident) (other : Nat) :=
  if other = key then some id else none

theorem named (key : Nat) (id : ident) : MapsSlot (symbols key id) key id := by
  simp [MapsSlot,symbols]

namespace Prepared
variable (h : Prepared ctx tree bindings x callee body) [SupportsPure extras ctx.store]

def args (h : Prepared ctx tree bindings x callee body) : Arguments ctx extras size (params k) :=
  .cons (Argument.integer (ctx := ctx) (extra := ctx.store) (extras := extras)
    (size := size) k (tempId scope.length) (h.arg.assign size extras) (by
      rintro i _ _ _ _ _ ⟨_,_,_,rfl⟩
      obtain ⟨_,run⟩ := h.arg.defined i
      exact ⟨_,run.range,PTree.gss _ _ _⟩)) .nil

theorem original :
    (h.args size extras).source (d := .integer (.fixed r)) h.implementation callee rfl =
      invoke callee a body := by
  have eq : (h.args size extras).terms = terms k a := by
    funext i
    match i with
    | ⟨0,_⟩ => rfl
  exact congrArg (h.implementation.invoke callee rfl) eq

theorem eval {i le m tr last after vs}
    (run : (h.args size extras).Eval i le m tr last after vs) :
    tr = E0 ∧ after = m ∧ vs = [intValue k (convertInt k (x i))] ∧
    IntegerMatches ((bindings i).inScope scope) last ∧
    ∀ other, other ≠ tempId scope.length → PTree.get other last = PTree.get other le := by
  obtain ⟨_,_,_,_,_,_,⟨⟨rfl,rfl,kept,rfl⟩,z,held,rfl⟩,⟨rfl,rfl,rfl,rfl⟩,_,rfl,rfl⟩ := run
  obtain ⟨_,evidence⟩ := h.arg.defined i
  have eq := held.unique (y := x i) ⟨evidence.range,PTree.gss _ _ _⟩
  subst z
  exact ⟨rfl,rfl,rfl,kept,fun _ ne => PTree.gso _ _ ne⟩

variable [Supports (frameHistory (bytes k)) extras ctx.store]
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)

def call (h : Prepared ctx tree bindings x callee body) (id dst : ident)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick) :=
  letI : Supports (frameHistory (parameterBytes [k])) extras ctx.store :=
    inferInstanceAs (Supports (frameHistory (bytes k)) extras ctx.store)
  callFor size extras body h.bodyReady callee h.resources (h.args size extras)
    Eq id dst (named callee.toNat id) (fun _ => tick _) (h.original size extras)

def entry (body : Body k r x y) (scope : List Type) (bindings : I → IntegerBindings)
    (id : ident) : Entry I := fun i _ g e le _ =>
  Resolves g e id (.Internal (fn body)) [intType k] (intType r) ∧
    IntegerMatches ((bindings i).inScope scope) le

def result (r : IntKind) (scope : List Type) (bindings : I → IntegerBindings)
    (y : I → Int) (i : I) (le : temp_env) (m : mem) : Post := fun tr last after =>
  tr = E0 ∧ Mem.unchanged_on (fun b _ => Mem.valid_block m b) m after ∧
    IntegerMatches ((bindings i).inScope scope) last ∧
    (∀ other, other ≠ tempId scope.length → PTree.get other last = PTree.get other le) ∧
    HoldsInt last (tempId scope.length) r (y i)

def saved (r : IntKind) (scope : List Type) (offset : Nat) (bindings : I → IntegerBindings)
    (y : I → Int) (i : I) (le : temp_env) (m : mem) : Post := fun tr last after =>
  tr = E0 ∧ Mem.unchanged_on (fun b _ => Mem.valid_block m b) m after ∧
    IntegerMatches ((bindings i).inScope scope) last ∧
    (∀ other, other ≠ tempId scope.length →
      other ≠ tempId (scope.length + offset) → PTree.get other last = PTree.get other le) ∧
    HoldsInt last (tempId (scope.length + offset)) r (y i)

/-- A saved call result may need to survive evaluation of another operand.
Place it above the caller's input slots. Only the scratch slot and this
destination may be modified. -/
def assignAt (h : Prepared ctx tree bindings x callee body) (id : ident) (offset : Nat)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick) :
    Certified ((h.args size extras).context ctx.store) extras (invoke callee a body)
      (fun src code => src = (h.args size extras).source (d := .integer (.fixed r))
        h.implementation callee rfl ∧ (h.args size extras).origins ∧
        MapsSlot (symbols callee.toNat id) callee.toNat id ∧
        code = (h.args size extras).wrap (callCode (some (tempId (scope.length + offset))) id
          [intType k] (intType r) (h.args size extras).registers))
      size (entry body scope bindings id) (saved r scope offset bindings y) := by
  let c := h.call size extras id (tempId (scope.length + offset)) tick
  refine ⟨h.resources.transfer rfl,c.code,c.bounds,
    ⟨(h.original size extras).symm,c.original.2.1,c.original.2.2.1,c.original.2.2.2.2⟩,?_⟩
  rintro i xi g f cont e le m ⟨link,matched⟩
  apply Total.weaken (c.execute i xi g f cont e le m ⟨link,⟨matched,?_⟩,?_⟩)
  · rintro _ _ ⟨⟨last,after,eq,_,_,_,_,_,_,ev,_,⟨rfl,same,_,rfl,_,returned⟩,tr,rfl⟩,cost⟩
    obtain ⟨first,rfl,_,kept,unchanged⟩ := h.eval size extras ev
    rw [first] at tr
    refine ⟨⟨_,_,eq,tr,same,?_,?_,(body.evaluates i).range,?_⟩,cost⟩
    · intro j t z found
      have lt := (IntegerBindings.inScope_slot found).1
      have fresh : tempId j ≠ tempId (scope.length + offset) := by
        intro clash
        have := tempId_injective clash
        omega
      exact (PTree.gso _ _ fresh).trans (kept j t z found)
    · exact fun other arg ret => (PTree.gso _ _ ret).trans (unchanged other arg)
    · exact (PTree.gss _ _ _).trans (congrArg some returned)
  · intro _ _ _ _ _
    refine ⟨trivial,?_⟩
    rintro _ _ _ _ ⟨_,rfl,_,_⟩
    rfl
  · exact fun _ _ _ _ ev => ⟨_,rfl,(h.eval size extras ev).2.2.1⟩

/-- The code uses the first fresh slot for the argument and overwrites it
only on return. The caller needs just its own bindings and the linked function. -/
def assign (h : Prepared ctx tree bindings x callee body) (id : ident)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick) :
    Certified ((h.args size extras).context ctx.store) extras (invoke callee a body)
      (fun src code => src = (h.args size extras).source (d := .integer (.fixed r))
        h.implementation callee rfl ∧ (h.args size extras).origins ∧
        MapsSlot (symbols callee.toNat id) callee.toNat id ∧
        code = (h.args size extras).wrap (callCode (some (tempId scope.length)) id
          [intType k] (intType r) (h.args size extras).registers))
      size (entry body scope bindings id) (result r scope bindings y) := by
  exact (h.assignAt size extras id 0 tick).mapPost (result r scope bindings y)
    fun _ _ _ _ _ _ out =>
      ⟨out.1,out.2.1,out.2.2.1,fun j ne => out.2.2.2.1 j ne ne,out.2.2.2.2⟩

def operand (h : Prepared ctx tree bindings x callee body) (id : ident)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick) :=
  Argument.scalar (d := .integer (.fixed r)) (ctx := ctx) (extras := extras) (size := size)
    (extra := ((h.args size extras).context ctx.store).store)
    (tempId scope.length) (h.assign size extras id tick)
    (by rintro i _ _ _ _ _ ⟨_,_,_,_,held⟩; exact ⟨_,held⟩)

theorem observed (id : ident) {i le m tr last after z}
    (run : (h.operand size extras id tick).post i le m tr last after z) :
    tr = E0 ∧ Mem.unchanged_on (fun b _ => Mem.valid_block m b) m after ∧
    IntegerMatches ((bindings i).inScope scope) last ∧ z = y i := by
  obtain ⟨⟨silent,same,kept,_,held⟩,range,read⟩ := run
  exact ⟨silent,same,kept,(held.unique (y := z) ⟨range,read⟩).symm⟩

end Prepared

/-- A one-definition image for expression coverage, retaining the caller's
composite layouts. The execution theorem permits other linked images. -/
def linked (body : BodyFor ks r vs y) (id : ident) (layouts : program) : program :=
  { layouts with prog_defs := [(id,.Gfun (.Internal (functionFor body)))], prog_public := [id], prog_main := id }

theorem resolves (body : BodyFor ks r vs y) {id : ident} (layouts : program) {e : env}
    (visible : PTree.get id e = none) :
    Resolves (globalenv (linked body id layouts)) e id (.Internal (functionFor body)) (ks.map intType) (intType r) :=
  ⟨signature body,visible,tempId 0,PTree.gss id (tempId 0) (PTree.empty ident),rfl⟩

theorem initialized (body : BodyFor ks r vs y) (id : ident) (layouts : program) :
    ∃ m, Genv.init_mem (Static.image (linked body id layouts)) = some m := by
  apply Static.init_exists
  intro key v here
  cases here with
  | tail _ later => cases later

/-- Use the actual initial image when constructing caller storage.
All later allocations are distinct from the function block. -/
def initial (body : BodyFor ks r vs y) (id : ident) (layouts : program) :=
  (Genv.init_mem (Static.image (linked body id layouts))).get
    (Option.isSome_iff_exists.mpr (initialized body id layouts))

/-- Every stored integer return has a real linked frame and terminating
execution on all its declared inputs. The image here witnesses expression
entry. The return rule also works in a larger caller's actual memory. -/
theorem definition_correct (b : BodyFor ks r vs y)
    (ready : Control.Prepared limits (.integer b.term) (fun i => lookup (vs i) 0) y)
    (id : ident) (layouts : program) :
    let image := linked b id layouts
    (definition b ready).Executable ∧ Nonempty I ∧ CExpr.ResourceProof limits b.term.expr ∧
    (∀ n t m, (definition b ready).usage n t m ↔
      t = (definition b ready).declaredTime n ∧ m = (definition b ready).declaredMem n) ∧
    (∃ m, Genv.init_mem (Static.image image) = some m) ∧
    Resolves (globalenv image) empty_env id (.Internal (functionFor b)) (ks.map intType) (intType r) ∧
    ∀ i xi m n, Returns standard (costsFor (parameterBytes ks)) n xi (globalenv image)
      (.Internal (functionFor b)) (actuals (bindingsFor (vs i) 0)) m
      (fun tr v after => tr = E0 ∧ v = intValue r (y i) ∧ InRange r (y i) ∧
        Mem.unchanged_on (fun p _ => Mem.valid_block m p) m after) := by
  intro image
  refine ⟨defined b ready,ready.domain,ready.resources,?_,initialized b id layouts,
    resolves b layouts (PTree.gempty _ _),?_⟩
  · intro n t m
    rw [(costs b ready n).1,(costs b ready n).2]
    exact usage_exact b ready n t m
  · intro i xi m n
    exact returnsFor (ctx := ScopedDraft.empty []) (fun _ => n) .nil b i xi _ m _
      (fun _ kept => ⟨rfl,rfl,(b.evaluates i).range,kept⟩)

theorem Prepared.covered (h : Prepared ctx tree bindings x callee body) (id : ident)
    [SupportsPure extras ctx.store] [Supports (frameHistory (bytes k)) extras ctx.store]
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick) :
    (h.assign size extras id tick).Covered := by
  let layouts : program := ⟨[],[],id,[],PTree.empty _,rfl⟩
  obtain ⟨m,_⟩ := initialized body id layouts
  exact ⟨h.arg.domain,fun i => ⟨Main.noProviders,globalenv (linked body id layouts),empty_env,_,m,
    resolves body layouts (PTree.gempty _ _),(bindings i).initialized scope⟩⟩

end LeanC.Native.IntegerCall
