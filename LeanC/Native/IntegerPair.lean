import LeanC.IntegerPair
import LeanC.Native.IntegerCall
import LeanC.Native.CertifiedBinary
import LeanC.Native.OperandUse

namespace LeanC.Native
open LeanC.Clight LeanC.Clight.ObjectModel LeanC.Clight.IntegerModel LeanC.Native.Resource
open LeanC.Native.Parameters LeanC.Native.IntegerCall
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

open LeanC.Native.Aggregate
open CompCert4Lean.Common.Events (Eapp)
namespace IntegerCall
variable {I : Type u} {scope : List Type} {ctx : ScopedDraft scope}
    {bindings : I → IntegerBindings} {sz sz' : CIntSize} {sg sg' : Bool}
    {a : CExpr (ScopedDraft scope) (CIntType sz sg)}
    {b : CExpr (ScopedDraft scope) (CIntType sz' sg')}
    {l : Control a} {t : Control b} {k r j s d : IntKind}
    {x y w v z : I → Int} {f : IntegerCall.Callee scope k r} {g : IntegerCall.Callee scope j s} {left : Body k r x y} {right : Body j s w v}
    {one : Prepared ctx l bindings x f left} {two : Prepared ctx t bindings w g right}
namespace Together

def firstId (scope : List Type) (f g : Nat) :=
  if f = g then tempId (scope.length+1) else tempId (scope.length+2)

theorem distinct (scope : List Type) {f g : Nat} (ne : f ≠ g) :
    firstId scope f g ≠ tempId (scope.length+1) := by
  erw [firstId,ite_eq_right ne]
  intro h
  have := tempId_injective h
  omega

def slotMap (scope : List Type) (f g : Nat) :=
  pairedSymbols g f (tempId (scope.length+1)) (firstId scope f g)

theorem namedBoth (scope : List Type) (f g : Nat) :
    MapsSlot (slotMap scope f g) f (firstId scope f g) ∧
    MapsSlot (slotMap scope f g) g (tempId (scope.length+1)) := by
  apply And.symm
  apply paired
  constructor
  · rintro rfl
    exact (ite_eq_left rfl).symm
  · intro eq
    by_cases h : g = f
    · exact h
    exact (distinct scope (Ne.symm h) eq.symm).elim

end Together

/-- Install two distinct definitions in one environment. The order
fixes the two global blocks independently of the parameter types. -/
def pairImage (leftId rightId : ident) (first second : function) (layouts : program) : program :=
  { layouts with
    prog_defs := [(rightId,.Gfun (.Internal second)),(leftId,.Gfun (.Internal first))]
    prog_public := [rightId,leftId]
    prog_main := rightId }

theorem pair_resolves {leftId rightId : ident} {first second : function}
    {a b : List Ctypes.type} {r s : Ctypes.type}
    (distinct : leftId ≠ rightId)
    (one : type_of_fundef (.Internal first) = .Tfunction a r CompCert4Lean.Common.AST.cc_default)
    (two : type_of_fundef (.Internal second) = .Tfunction b s CompCert4Lean.Common.AST.cc_default)
    (layouts : program) :
    let g := globalenv (pairImage leftId rightId first second layouts)
    Resolves g empty_env leftId (.Internal first) a r ∧
    Resolves g empty_env rightId (.Internal second) b s := by
  let table := PTree.set rightId (tempId 0) (PTree.empty ident)
  exact ⟨⟨one,PTree.gempty _ _,tempId 1,PTree.gss _ (tempId 1) table,rfl⟩,
    ⟨two,PTree.gempty _ _,tempId 0,(PTree.gso (tempId 1) table distinct.symm).trans
      (PTree.gss _ _ _),rfl⟩⟩

theorem pair_initialized (leftId rightId : ident) (first second : function) (layouts : program) :
    ∃ m, Genv.init_mem (Static.image (pairImage leftId rightId first second layouts)) = some m := by
  apply Static.init_exists
  intro key v here
  cases here with
  | tail _ later => cases later with
    | tail _ last => cases last

namespace Compatible
open Together

/-- Linking depends only on the two typed definitions. The source of
an argument can change without introducing a new linker. -/
def linked (_pair : Compatible f left g right) (layouts : program) : program :=
  if f.toNat = g.toNat then IntegerCall.linked right (tempId (scope.length+1)) layouts
  else pairImage (firstId scope f.toNat g.toNat) (tempId (scope.length+1)) (fn left) (fn right) layouts

def Links (_pair : Compatible f left g right) (ge : genv) (e : env) : Prop :=
  Resolves ge e (firstId scope f.toNat g.toNat) (.Internal (fn left)) [intType k] (intType r) ∧
    Resolves ge e (tempId (scope.length+1)) (.Internal (fn right)) [intType j] (intType s)

theorem resolves (pair : Compatible f left g right) (layouts : program) :
    pair.Links (globalenv (pair.linked layouts)) empty_env := by
  unfold Links linked
  by_cases eq : f.toNat = g.toNat
  · erw [ite_eq_left eq]
    obtain ⟨rfl,rfl,tree,_⟩ := Or.resolve_left pair (fun ne => ne eq)
    have same : fn left = fn right := by unfold fn functionFor; erw [tree]
    erw [firstId,ite_eq_left eq,same]
    exact ⟨IntegerCall.resolves right layouts (PTree.gempty _ _),
      IntegerCall.resolves right layouts (PTree.gempty _ _)⟩
  · erw [ite_eq_right eq]
    exact pair_resolves (distinct scope eq) rfl rfl layouts

theorem initialized (pair : Compatible f left g right) (layouts : program) :
    ∃ m, Genv.init_mem (Static.image (pair.linked layouts)) = some m := by
  unfold linked
  by_cases eq : f.toNat = g.toNat
  · erw [ite_eq_left eq]
    exact IntegerCall.initialized _ _ _
  erw [ite_eq_right eq]
  exact pair_initialized _ _ _ _ layouts

def initial (pair : Compatible f left g right) (layouts : program) :=
  (Genv.init_mem (Static.image (pair.linked layouts))).get
    (Option.isSome_iff_exists.mpr (pair.initialized layouts))

end Compatible

namespace Together
abbrev linked (pair : Together one two) := Compatible.linked pair
abbrev Links (pair : Together one two) := Compatible.Links pair
abbrev initial (pair : Together one two) := Compatible.initial pair

theorem resolves (pair : Together one two) (layouts : program) :
    pair.Links (globalenv (pair.linked layouts)) empty_env :=
  Compatible.resolves pair layouts

theorem initialized (pair : Together one two) (layouts : program) :
    ∃ m, Genv.init_mem (Static.image (pair.linked layouts)) = some m :=
  Compatible.initialized pair layouts

variable (size : I → Nat) (extras : Rules ctx.rs)
    [SupportsPure extras ctx.store] [Supports (frameHistory (bytes k)) extras ctx.store]
    [Supports (frameHistory (bytes j)) extras ctx.store]
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)

/-- Keep the first result separate from the scratch slot used for both arguments. -/
def lhs (_pair : Together one two)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n) :=
  Argument.scalar (d := .integer (.fixed r)) (ctx := ctx) (extras := extras) (size := size)
    (extra := ((one.args size extras).context ctx.store).store)
    (tempId (scope.length+3)) (one.assignAt size extras (firstId scope f.toNat g.toNat) 3 tick)
    (by rintro i _ _ _ _ _ ⟨_,_,_,_,held⟩; exact ⟨_,held⟩)

def rhs (_pair : Together one two)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n) :=
  two.operand size extras (tempId (scope.length+1)) tick

def operands (pair : Together one two)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n) :=
  BinaryInteger.operands (pair.lhs size extras tick) (pair.rhs size extras tick)

variable (pair : Together one two)

theorem ready {i xi ge e le m} (link : pair.Links ge e)
    (inputs : IntegerMatches ((bindings i).inScope scope) le) :
    (pair.operands size extras tick).Ready i xi ge e le m := by
  refine ⟨⟨link.1,inputs⟩,?_⟩
  intro first mid next val out
  refine ⟨⟨⟨link.2,out.1.2.2.1⟩,?_⟩,?_⟩
  · intro _ _ _ _ _
    refine ⟨trivial,?_⟩
    rintro _ _ _ _ ⟨_,rfl,_,_⟩
    rfl
  · rintro _ _ _ _ ⟨_,_,_,_,_,_,out2,⟨_,rfl,_,_⟩,_,_,_⟩
    apply out2.1.2.2.2.1
    change tempId (scope.length+3) ≠ tempId scope.length
    intro eq
    have := tempId_injective eq
    omega

def Results (_pair : Together one two) (i : I) (le : temp_env) (m : mem) : Post :=
  fun tr last after =>
    tr = E0 ∧ Mem.unchanged_on (fun b _ => Mem.valid_block m b) m after ∧
    IntegerMatches ((bindings i).inScope scope) last ∧
    (∀ n, n < scope.length → PTree.get (tempId n) last = PTree.get (tempId n) le) ∧
    HoldsInt last (tempId (scope.length+3)) r (y i) ∧ HoldsInt last (tempId scope.length) s (v i)

theorem evaluated {i le m tr last after vs}
    (run : (pair.operands size extras tick).Eval i le m tr last after vs) :
    pair.Results i le m tr last after := by
  obtain ⟨_,mid,next,_,_,_,⟨⟨rfl,same,_,kept,first⟩,_⟩,
    ⟨_,_,_,_,_,_,⟨⟨rfl,same',ints,kept',second⟩,_⟩,⟨rfl,rfl,rfl,rfl⟩,_,rfl,rfl⟩,saved,rfl,rfl⟩ := run
  refine ⟨rfl,?_,ints,?_,⟨first.1,saved.trans first.2⟩,second⟩
  · apply Mem.unchanged_on_trans _ _ _ _ same
    exact Mem.unchanged_on_implies _ _ _ _ same' fun _ _ valid _ =>
      Mem.valid_block_unchanged_on _ _ _ _ same valid
  · intro n lt
    have ne : tempId n ≠ tempId scope.length := fun eq => Nat.ne_of_lt lt (tempId_injective eq)
    exact (kept' _ ne).trans (kept _ ne (by intro eq; have := tempId_injective eq; omega))


def KeepsLimits (pair : Together one two)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n) :=
  (pair.operands size extras tick).KeepsLimits

/-- The same two calls can supply an operator or a store. Use the
existing argument sequencing rule and retain the caller's limits. -/
def thenUse {α : Type} [IsCType α] {write : Option (StoreRhs scope)}
    (pair : Together one two) (src : CExpr (ScopedDraft scope) α)
    (resources : CExpr.ResourceProof ctx src write)
    (use : expr → expr → statement) (bounds : RStore [StepCost, Storage])
    (origin : CExpr (ScopedDraft scope) α → (expr → expr → statement) → Prop)
    (original : origin src use)
    (before : Entry I) (post : I → temp_env → mem → Post)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    (limits : pair.KeepsLimits size extras tick)
    (finish : ∀ i xi ge fn cont e le m, before i xi ge e le m →
      ∀ tr mid changed, pair.Results i le m tr mid changed →
        Executes (required extras) (withExtras bounds ctx.store) (size i)
          xi ge fn cont e mid changed (use (.Etempvar (tempId (scope.length+3)) (intType r))
            (.Etempvar (tempId scope.length) (intType s))) (post i mid changed)) :
    Certified ctx extras src (write := write)
      (fun source code => origin source use ∧
        MapsSlot (slotMap scope f.toNat g.toNat) f.toNat (firstId scope f.toNat g.toNat) ∧
        MapsSlot (slotMap scope f.toNat g.toNat) g.toNat (tempId (scope.length+1)) ∧
        (pair.operands size extras tick).origins ∧
        code = (pair.operands size extras tick).wrap
          (use (.Etempvar (tempId (scope.length+3)) (intType r))
            (.Etempvar (tempId scope.length) (intType s))))
      size (fun i xi ge e le m => pair.Links ge e ∧
        IntegerMatches ((bindings i).inScope scope) le ∧ before i xi ge e le m)
      (Certified.sequencePost pair.Results post) := by
  let args := pair.operands size extras tick
  let code := use (.Etempvar (tempId (scope.length+3)) (intType r))
    (.Etempvar (tempId scope.length) (intType s))
  have namesOk := namedBoth scope f.toNat g.toNat
  refine ⟨resources,args.wrap code,args.bounds bounds,⟨original,namesOk.1,namesOk.2,args.original,rfl⟩,?_⟩
  rintro i xi ge fn cont e le m ⟨links,inputs,start⟩
  apply args.thenUse (code := code) (bounds := bounds) (tick _)
    (pair.ready size extras tick links inputs) limits
  intro tr mid changed vs ev
  have result := pair.evaluated size extras tick ev
  exact ⟨result,finish i xi ge fn cont e le m start tr mid changed result⟩

namespace Binary
variable {op : BinaryInteger r s d} {pair : Together one two}

def assign (h : pair.Binary op z)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (limits : pair.KeepsLimits size extras tick := by intro _ _ _ _ ok; exact ok) :=
  pair.thenUse size extras (op.source (invoke f a left) (invoke g b right)) h.resources
    (fun x y => .Sset (tempId scope.length) (op.node x y)) oneStepCosts
    (fun src use => src = op.source (invoke f a left) (invoke g b right) ∧
      use = fun x y => statement.Sset (tempId scope.length) (op.node x y))
    ⟨rfl,rfl⟩ (fun _ _ _ _ _ _ => True)
    (fun i le m tr last after => tr = E0 ∧ after = m ∧
      last = PTree.set (tempId scope.length) (intValue d (z i)) le ∧
      HoldsInt last (tempId scope.length) d (z i)) tick limits (by
      rintro i xi ge fn cont e le m _ tr mid changed ⟨_,_,_,_,first,second⟩
      obtain ⟨range,eval⟩ := op.correct first.1 second.1 (h.defined i) ge.genv_cenv changed
      apply Executes.set (binary_exact (intType d) (temp_exact (intType r) first.2)
        (temp_exact (intType s) second.2) eval)
      · apply tick _
        rfl
      · exact ⟨rfl,rfl,rfl,range,PTree.gss _ _ _⟩)

theorem covered (h : pair.Binary op z)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (limits : pair.KeepsLimits size extras tick := by intro _ _ _ _ ok; exact ok) :
    (h.assign size extras tick limits).Covered := by
  let layouts : program := ⟨[],[],tempId 0,[],PTree.empty _,rfl⟩
  exact ⟨one.arg.domain,fun i => ⟨Main.noProviders,globalenv (pair.linked layouts),empty_env,_,
    pair.initial layouts,pair.resolves layouts,(bindings i).initialized scope,trivial⟩⟩

end Binary
end Together
end IntegerCall
end LeanC.Native
