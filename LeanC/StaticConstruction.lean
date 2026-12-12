import LeanC.StaticSource
import LeanC.ControlConstruction

namespace LeanC.Native.Static
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.ObjectModel

variable {Γ : Type u} [CContext Γ] {γ : Type} [IsCType γ] {sz : CIntSize} {sg : Bool}
    {ix : CExpr Γ (CIntType sz sg)} {p : Control ix} {s : StaticLiteral}
    {x : Int} {n : Nat} {bindings : IntegerBindings}

/-- The same source operands and destination determine one program for
all inputs, including when the index itself requires control flow. -/
def computedExpr (base : CExpr Γ γ) (same : resolve base = some s)
    (ix : CExpr Γ (CIntType sz sg)) : CExpr Γ s.element.type :=
  .indexAt base ((resolve_type same).trans s.arrayType) ix

/-- A source read evaluates the selected control path and then checks
the signed result against the exact literal extent. -/
def Reads (s : StaticLiteral) (bindings : IntegerBindings) (p : Control ix) (z : Int) (n : Nat) : Prop :=
  ∃ x, Control.EvalIn bindings p x n ∧ lookup s x = some z

theorem reads_domain :
    (∃ z, Reads s bindings p z n) ↔
    ∃ x, Control.EvalIn bindings p x n ∧ 0 ≤ x ∧ x < (s.count : Int) := by
  constructor
  · rintro ⟨_, x, run, read⟩
    exact ⟨x, run, (lookup_domain _ _).mp (by rw [read]; rfl)⟩
  · rintro ⟨x, run, bound⟩
    exact ⟨_, x, run, (Option.some_get ((lookup_domain s x).mpr bound)).symm⟩

def result (s : StaticLiteral) (x : Int) (ok : 0 ≤ x ∧ x < (s.count : Int)) : Int :=
  (lookup s x).get ((lookup_domain s x).mpr ok)

theorem reads_result (run : Control.EvalIn bindings p x n) (ok : 0 ≤ x ∧ x < (s.count : Int)) :
    Reads s bindings p (result s x ok) n :=
  ⟨x, run, (Option.some_get _).symm⟩


/-- Derive the existing literal-pool entries from the actual contents.
The first projection counts array elements. The second counts bytes. -/
def cellEntry (lit : CheckedStaticLiteral) : LiteralPoolEntry :=
  ⟨lit.source.type,lit.source.count⟩

def byteEntry (lit : CheckedStaticLiteral) : LiteralPoolEntry :=
  ⟨lit.source.type,litMemFnWithWidth (integerBytes lit.source.element.kind).toNat lit.source.literal 0⟩

theorem byteEntry_size (lit : CheckedStaticLiteral) :
    (byteEntry lit).cells = (staticBytes lit.source.element.kind lit.source.values).toNat := by
  obtain ⟨s,fit⟩ := lit
  change litMemFnWithWidth _ s.literal 0 = (integerBytes s.element.kind * (s.values.length : Int)).toNat
  rw [s.values_length,Int.toNat_mul (by
    cases s.element.kind <;> decide) (Int.natCast_nonneg _),Int.toNat_natCast]
  cases s with
  | string text => exact (Nat.one_mul _).symm
  | table => rfl

theorem pool_cells (lits : List CheckedStaticLiteral) :
    poolCells (lits.map cellEntry) = (lits.map fun l => l.source.values.length).sum := by
  simp [poolCells,Function.comp_def,cellEntry,StaticLiteral.values_length]

variable {scope : List Type} {ctx : ScopedDraft scope}
    {α : Type} [IsCType α] {base : CExpr (ScopedDraft scope) α}
    {lit : CheckedStaticLiteral} {pos : Fin lit.source.count}

theorem literal_cost (same : resolve base = some s) (size : Nat) :
    exprTimeFn base size = 1 ∧ exprMemFn base size = s.count := by
  cases base with
  | lit l ok =>
    cases l <;> cases same <;> exact ⟨rfl,rfl⟩
  | _ => cases same

theorem index_cost (same : Selects lit.source pos base) (size : Nat) :
    exprTimeFn base size = 2 ∧ exprMemFn base size = lit.source.count := by
  cases base with
  | index =>
    obtain ⟨time,cells⟩ := literal_cost same.1 size
    exact ⟨congrArg Nat.succ time,cells⟩
  | _ => contradiction

/-- Construction starts from the original CExpr, including hand-written
literals or indices. Selects prevents forged length or element evidence. -/
structure Prepared (ctx : ScopedDraft scope) (base : CExpr (ScopedDraft scope) α)
    (lit : CheckedStaticLiteral) : Prop where
  same : resolve base = some lit.source
  resources : CExpr.ResourceProof ctx base

structure PreparedIndex (ctx : ScopedDraft scope) (a : CExpr (ScopedDraft scope) α)
    (lit : CheckedStaticLiteral) (j : Fin lit.source.count) : Prop where
  same : Selects lit.source j a
  resources : CExpr.ResourceProof ctx a

theorem prepare (ctx : ScopedDraft scope) (a : CExpr (ScopedDraft scope) α)
    (lit : CheckedStaticLiteral) (same : resolve a = some lit.source := by rfl)
    (resources : CExpr.ResourceProof ctx a := by exact sourceResources) :
    Prepared ctx a lit := ⟨same,resources⟩

theorem prepareIndex (ctx : ScopedDraft scope) (a : CExpr (ScopedDraft scope) α)
    (lit : CheckedStaticLiteral) (j : Fin lit.source.count)
    (same : Selects lit.source j a := by exact ⟨rfl,rfl,rfl,rfl⟩)
    (resources : CExpr.ResourceProof ctx a := by exact sourceResources) :
    PreparedIndex ctx a lit j := ⟨same,resources⟩

abbrev constantContext (scope : List Type) :=
  ((ScopedDraft.empty scope).requiring (.time TimeComplexity_O1)).requiring
    (.memory MemoryComplexity_O1)

theorem prepareConstant (same : resolve base = some lit.source) :
    Prepared (constantContext scope) base lit := by
  refine ⟨same,CExpr.fixedResources fun n => ?_⟩
  have h := literal_cost same n
  have zero := literal_cost same 0
  exact ⟨h.1.trans zero.1.symm,h.2.trans zero.2.symm⟩

theorem prepareIndexConstant (same : Selects lit.source pos base) :
    PreparedIndex (constantContext scope) base lit pos := by
  refine ⟨same,CExpr.fixedResources fun n => ?_⟩
  have h := index_cost same n
  have zero := index_cost same 0
  exact ⟨h.1.trans zero.1.symm,h.2.trans zero.2.symm⟩

variable {I : Type v} {env : I → IntegerBindings} {value : I → Int}
    {idx : CExpr (ScopedDraft scope) (CIntType sz sg)} {tree : Control idx}

/-- The client specifies the element value on the input domain. The
intermediate index and number of tests are internal to the derivation. -/
structure PreparedRead (ctx : ScopedDraft scope) (base : CExpr (ScopedDraft scope) α)
    (lit : CheckedStaticLiteral) (tree : Control idx) (env : I → IntegerBindings)
    (value : I → Int) : Prop where
  same : resolve base = some lit.source
  resources : CExpr.ResourceProof ctx (computedExpr base same idx)
  domain : Nonempty I
  defined : ∀ i, ∃ tests, Reads lit.source (env i) tree (value i) tests

theorem prepareRead [Nonempty I] (ctx : ScopedDraft scope) (base : CExpr (ScopedDraft scope) α)
    (lit : CheckedStaticLiteral) (tree : Control idx)
    (defined : ∀ i, ∃ tests, Reads lit.source (env i) tree (value i) tests)
    (same : resolve base = some lit.source := by rfl)
    (resources : CExpr.ResourceProof ctx (computedExpr base same idx) := by exact sourceResources) :
    PreparedRead ctx base lit tree env value := ⟨same,resources,inferInstance,defined⟩

theorem computed_cost (same : resolve base = some lit.source) (tree : Control idx) (size : Nat) :
    exprTimeFn (computedExpr base same idx) size = 1 + exprTimeFn idx 0 + 1 ∧
    exprMemFn (computedExpr base same idx) size = lit.source.count := by
  obtain ⟨t,m⟩ := literal_cost same size
  obtain ⟨it,im⟩ := tree.constant size
  simp only [computedExpr,exprTimeFn,exprMemFn,t,m,it,im,Nat.max_zero,and_self]

theorem prepareReadConstant [Nonempty I] (same : resolve base = some lit.source)
    (defined : ∀ i, ∃ tests, Reads lit.source (env i) tree (value i) tests) :
    PreparedRead (constantContext scope) base lit tree env value := by
  refine prepareRead _ _ _ _ defined same (CExpr.fixedResources fun n => ?_)
  have h := computed_cost same tree n
  have zero := computed_cost same tree 0
  exact ⟨h.1.trans zero.1.symm,h.2.trans zero.2.symm⟩

theorem PreparedRead.inScope (h : PreparedRead ctx base lit tree env value) (i : I) :
    ∃ tests, Reads lit.source ((env i).inScope scope) tree (value i) tests := by
  obtain ⟨tests,x,run,read⟩ := h.defined i
  exact ⟨tests,x,run.inScope,read⟩

theorem PreparedRead.inBounds (h : PreparedRead ctx base lit tree env value) (i : I) :
    ∃ x tests, Control.EvalIn (env i) tree x tests ∧ 0 ≤ x ∧ x < (lit.source.count : Int) ∧
      lookup lit.source x = some (value i) := by
  obtain ⟨tests,x,run,read⟩ := h.defined i
  have inside := (lookup_domain lit.source x).mp (by rw [read]; rfl)
  exact ⟨x,tests,run,inside.1,inside.2,read⟩

/-- The signed index must have a value on the path actually taken.
The pool footprint and work of the load are included at every size. -/
theorem PreparedRead.pathBounds (h : PreparedRead ctx base lit tree env value) (i : I) (size : Nat) :
    let e := computedExpr base h.same idx
    (((base.usage size).seq (tree.pathCost ((env i).inScope scope) size)).seq .unit).Fits
      ((e.resource CExpr.work).val size) ((e.resource CExpr.scratch).val size) := by
  intro e
  obtain ⟨_,_,run,_⟩ := h.inScope i
  have index := run.path_bounds size
  rw [(idx.standard size).1,(idx.standard size).2] at index
  rw [(e.standard size).1,(e.standard size).2]
  exact ((base.usage_fits size).seq index).op

/-- A prepared index that stays inside the original bound determines
the returned value without a separate lookup proof from its caller. -/
theorem prepareFromControl {indices : I → Int}
    (same : resolve base = some lit.source)
    (index : Control.Prepared (constantContext scope) tree env indices)
    (inside : ∀ i, 0 ≤ indices i ∧ indices i < (lit.source.count : Int)) :
    PreparedRead (constantContext scope) base lit tree env
      (fun i => result lit.source (indices i) (inside i)) := by
  letI := index.domain
  apply prepareReadConstant same
  intro i
  obtain ⟨n,run⟩ := index.defined i
  exact ⟨n,reads_result run (inside i)⟩

end LeanC.Native.Static
