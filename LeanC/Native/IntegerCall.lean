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

def slot (_ : Nat) (t : IntKind) := localPlace (tempId 0) (intType t)
def bodyCode (body : Body k r x y) := lowerIntegerWith slot body.term.tree
def fn (body : Body k r x y) : function :=
  ⟨intType r,cc_default,[(tempId 0,intType k)],[],[],.Sreturn (some (bodyCode body))⟩

def pre (k : IntKind) (x : I → Int) : Arguments.Requires I :=
  fun i _ _ vs _ => vs = [intValue k (convertInt k (x i))]

def post (r : IntKind) (y : I → Int) : Arguments.Ensures I := fun i _ m tr v after =>
  tr = E0 ∧ Mem.unchanged_on (fun b _ => Mem.valid_block m b) m after ∧ v = intValue r (y i)

def bytes (k : IntKind) := Heap.stride (.integer (.fixed k))

variable (size : I → Nat) (extras : Rules ctx.rs)

/-- The existing parameter frame rule supplies the exact memory for the
integer derivation and frees that frame before returning the result. -/
theorem returns [Supports (frameHistory (bytes k)) extras ctx.store]
    (body : Body k r x y) (i : I) (xi : ExternalCalls) (g : genv)
    (vs : List val) (m : mem) (ok : pre k x i xi g vs m) :
    Returns (required extras) (withExtras (costsFor (bytes k)) ctx.store) (size i) xi g
      (.Internal (fn body)) vs m (post r y i vs m) := by
  cases ok
  let param : Binding := ⟨tempId 0,.integer (.fixed k),convertInt k (x i),convert_range _ _⟩
  have names : ([param].map Binding.id).Nodup := List.nodup_cons.mpr ⟨List.not_mem_nil,.nil⟩
  obtain ⟨e,allocated,next,after,frame⟩ := frame_exists g m names
  have read : ExactValue g e (create_undef_temps []) next (bodyCode body) (intValue r (y i)) := by
    apply integer_exact_with (slot := slot) (body.evaluates i) (by intros; rfl)
    intro j t z found
    unfold parameter at found
    split at found
    · cases Option.some.inj found
      exact frame.bound.read (a := param) (.head _) _
    · contradiction
  have amount : frameBytes g (formals [param]) = bytes k := by cases k <;> rfl
  have cast : Cop.sem_cast (intValue r (y i)) (typeof (bodyCode body)) (intType r) next =
      some (intValue r (y i)) := by
    rw [bodyCode,lowerIntegerWith_type (by intros; rfl),IntegerTerm.tree_kind]
    have h := int_cast r r (body.evaluates i).range next
    rw [convert_preserves (show InRange r (y i) from (body.evaluates i).range)] at h
    exact h
  exact frame.returns (ctx := ctx) (extras := extras) (ty := intType r)
    (out := intValue r (y i)) (post := post r y i _ m) amount read cast
    ⟨rfl,frame.preserves,rfl⟩ (size i) xi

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
    (h.args size extras).source (d := .integer (.fixed r)) (contract body) callee rfl =
      invoke callee a body := by
  have eq : (h.args size extras).terms = terms k a := by
    funext i
    match i with
    | ⟨0,_⟩ => rfl
  exact congrArg ((contract body).invoke callee rfl) eq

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
  certifyCallIn (d := .integer (.fixed r)) ctx extras size (symbols callee.toNat id)
    (contract body) id dst callee rfl (h.args size extras)
    (by rw [h.original size extras]; exact h.resources)
    (.Internal (fn body)) (named callee.toNat id) rfl (costsFor (bytes k)) ctx.store (pre k x) (post r y)
    (fun _ => tick _) (returns size extras body)
    (by rintro i _ _ _ _ _ ⟨_,_,rfl⟩; exact ⟨_,(body.evaluates i).range,rfl⟩)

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
        (contract body) callee rfl ∧ (h.args size extras).origins ∧
        MapsSlot (symbols callee.toNat id) callee.toNat id ∧
        code = (h.args size extras).wrap (callCode (some (tempId (scope.length + offset))) id
          [intType k] (intType r) (h.args size extras).registers))
      size (entry body scope bindings id) (saved r scope offset bindings y) := by
  let c := h.call size extras id (tempId (scope.length + offset)) tick
  refine ⟨h.resources.transfer rfl,c.code,c.bounds,
    ⟨(h.original size extras).symm,c.original.2.1,c.original.2.2.1,c.original.2.2.2.2⟩,?_⟩
  rintro i xi g f cont e le m ⟨link,matched⟩
  apply Total.weaken (c.execute i xi g f cont e le m ⟨link,⟨matched,?_⟩,?_⟩)
  · rintro _ _ ⟨⟨last,after,eq,_,_,_,_,_,_,ev,_,⟨rfl,same,returned⟩,tr,rfl⟩,cost⟩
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
  · exact fun _ _ _ _ ev => (h.eval size extras ev).2.2.1

/-- The code uses the first fresh slot for the argument and overwrites it
only on return. The caller needs just its own bindings and the linked function. -/
def assign (h : Prepared ctx tree bindings x callee body) (id : ident)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick) :
    Certified ((h.args size extras).context ctx.store) extras (invoke callee a body)
      (fun src code => src = (h.args size extras).source (d := .integer (.fixed r))
        (contract body) callee rfl ∧ (h.args size extras).origins ∧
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
def linked (body : Body k r x y) (id : ident) (layouts : program) : program :=
  { layouts with prog_defs := [(id,.Gfun (.Internal (fn body)))], prog_public := [id], prog_main := id }

theorem resolves (body : Body k r x y) {id : ident} (layouts : program) {e : env}
    (visible : PTree.get id e = none) :
    Resolves (globalenv (linked body id layouts)) e id (.Internal (fn body)) [intType k] (intType r) :=
  ⟨rfl,visible,tempId 0,PTree.gss id (tempId 0) (PTree.empty ident),rfl⟩

theorem initialized (body : Body k r x y) (id : ident) (layouts : program) :
    ∃ m, Genv.init_mem (Static.image (linked body id layouts)) = some m := by
  apply Static.init_exists
  intro key v here
  cases here with
  | tail _ later => cases later

/-- Use the actual initial image when constructing caller storage.
All later allocations are distinct from the function block. -/
def initial (body : Body k r x y) (id : ident) (layouts : program) :=
  (Genv.init_mem (Static.image (linked body id layouts))).get
    (Option.isSome_iff_exists.mpr (initialized body id layouts))

theorem Prepared.covered (h : Prepared ctx tree bindings x callee body) (id : ident)
    [SupportsPure extras ctx.store] [Supports (frameHistory (bytes k)) extras ctx.store]
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick) :
    (h.assign size extras id tick).Covered := by
  let layouts : program := ⟨[],[],id,[],PTree.empty _,rfl⟩
  obtain ⟨m,_⟩ := initialized body id layouts
  exact ⟨h.arg.domain,fun i => ⟨Main.noProviders,globalenv (linked body id layouts),empty_env,_,m,
    resolves body layouts (PTree.gempty _ _),(bindings i).initialized scope⟩⟩

end LeanC.Native.IntegerCall
