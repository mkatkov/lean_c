import LeanC.StaticSource
import LeanC.Func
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

namespace LeanC.Native.Static.Copy
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.ObjectModel

variable {scope : List Type} {ctx : ScopedDraft scope} {I : Type u}
    (lit : CheckedStaticLiteral) (src dst pick : Fin lit.source.count)

abbrev Signature := CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false CInt32Type
abbrev Callee (scope : List Type) := CVarRef (ScopedDraft scope) Signature

/-- One table occurrence in the literal pool. Source, destination and
return read use its existing element type and checked extent. -/
def returned : CExpr DraftCtx CInt32Type :=
  .cast (lit.indexExpr DraftCtx pick) (by
    cases lit.source with
    | string => exact .charToInt .I32 true
    | table => exact .integer .I32 true)

def work :=
  (lit.indexExpr DraftCtx dst).operationCost (storeRhs (lit.indexExpr DraftCtx src))
    CExpr.work ⟨fun _ => 1⟩

def cells :=
  (lit.indexExpr DraftCtx dst).operationCost (storeRhs (lit.indexExpr DraftCtx src))
    CExpr.scratch CResource.zero

/-- Measure the return expression with the preceding assignment. This
measurement alone cannot authorize either a certified invocation or a program. -/
def contract :=
  let r := returned lit pick
  measureFunc (CFunctionType.mk : Signature) r
    (CResource.seqCombine (work lit src dst) (returnTime (exprTimeCost r))).val
    (CResource.seqCombine (cells lit src dst) (returnMem (exprMemCost r))).val
    ⟨fun _ => Nat.le_trans (Nat.le_succ _) (Nat.le_add_left _ _),
     fun _ => Nat.le_trans (Nat.le_max_left _ _) (Nat.le_max_right _ _)⟩

variable (callee : Callee scope)

def call := (contract lit src dst pick).invoke callee rfl (fun i => Fin.elim0 i)

def read := computedExpr (lit.expr (ScopedDraft scope)) (resolve_original lit _) (call lit src dst pick callee)

/-- The read of the source cell precedes the write, including self-copy. -/
def updated (values : Fin lit.source.count → Int) (j : Fin lit.source.count) :=
  if j = dst then values src else values j

variable (values : I → Fin lit.source.count → Int) (index : I → Fin lit.source.count)

def result (i : I) := updated lit src dst (values i) (index i)

/-- The returned index is read after the store and cast to the prototype's
signed result type. Every input must select a live cell. -/
structure Prepared (ctx : ScopedDraft scope) : Prop where
  writable : lit.source.form ≠ .stringStorage
  domain : Nonempty I
  valid : ∀ i j, InRange (literalKind lit.source.form) (values i j)
  selected : ∀ i, convertInt .s32 (updated lit src dst (values i) pick) = (index i).val
  invocation : CExpr.ResourceProof ctx (call lit src dst pick callee)
  resources : CExpr.ResourceProof ctx (read lit src dst pick callee)

theorem prepare [Nonempty I]
    (writable : lit.source.form ≠ .stringStorage)
    (valid : ∀ i j, InRange (literalKind lit.source.form) (values i j))
    (selected : ∀ i, convertInt .s32 (updated lit src dst (values i) pick) = (index i).val)
    (invocation : CExpr.ResourceProof ctx (call lit src dst pick callee) := by exact sourceResources)
    (resources : CExpr.ResourceProof ctx (read lit src dst pick callee) := by exact sourceResources) :
    Prepared lit src dst pick callee values index ctx :=
  ⟨writable,inferInstance,valid,selected,invocation,resources⟩

theorem costs (n : Nat) :
    (contract lit src dst pick).declaredTime n = 9 ∧
    (contract lit src dst pick).declaredMem n = lit.source.count ∧
    exprTimeFn (call lit src dst pick callee) n = 10 ∧
    exprMemFn (call lit src dst pick callee) n = lit.source.count ∧
    exprTimeFn (read lit src dst pick callee) n = 12 ∧
    exprMemFn (read lit src dst pick callee) n = lit.source.count := by
  have lhs := index_cost (lit := lit) (selects_original lit DraftCtx dst) n
  have rhs := index_cost (lit := lit) (selects_original lit DraftCtx src) n
  have ret := index_cost (lit := lit) (selects_original lit DraftCtx pick) n
  have base := literal_cost (resolve_original lit (ScopedDraft scope)) n
  have workEq : (work lit src dst).val n = 5 := by
    change ((lit.indexExpr DraftCtx dst).resource CExpr.work).val n +
      (((lit.indexExpr DraftCtx src).resource CExpr.work).val n + 1) = 5
    rw [((lit.indexExpr DraftCtx dst).standard n).1,((lit.indexExpr DraftCtx src).standard n).1,lhs.1,rhs.1]
  have memEq : (cells lit src dst).val n = lit.source.count := by
    change max (((lit.indexExpr DraftCtx dst).resource CExpr.scratch).val n)
      (max (((lit.indexExpr DraftCtx src).resource CExpr.scratch).val n) 0) = _
    rw [((lit.indexExpr DraftCtx dst).standard n).2,((lit.indexExpr DraftCtx src).standard n).2,lhs.2,rhs.2]
    simp
  have t : (contract lit src dst pick).declaredTime n = 9 := by
    change (work lit src dst).val n + (exprTimeFn (lit.indexExpr DraftCtx pick) n + 1 + 1) = _
    rw [workEq,ret.1]
  have m : (contract lit src dst pick).declaredMem n = lit.source.count := by
    change max ((cells lit src dst).val n) (max (exprMemFn (lit.indexExpr DraftCtx pick) n) 0) = _
    rw [memEq,ret.2]
    simp
  have ct : exprTimeFn (call lit src dst pick callee) n = 10 := by
    change 0 + (contract lit src dst pick).declaredTime n + 1 = _
    rw [t]
  have cm : exprMemFn (call lit src dst pick callee) n = lit.source.count := m
  refine ⟨t,m,ct,cm,?_,?_⟩
  · change exprTimeFn (lit.expr (ScopedDraft scope)) n + exprTimeFn (call lit src dst pick callee) n + 1 = _
    rw [base.1,ct]
  · change max (exprMemFn (lit.expr (ScopedDraft scope)) n) (exprMemFn (call lit src dst pick callee) n) = _
    rw [base.2,cm,Nat.max_self]

theorem Prepared.indexRange {lit : CheckedStaticLiteral} {src dst pick : Fin lit.source.count}
    {callee : Callee scope} {values : I → Fin lit.source.count → Int} {index : I → Fin lit.source.count}
    (h : Prepared lit src dst pick callee values index ctx) (i : I) :
    InRange .s32 (index i).val := by
  rw [← h.selected i]
  exact convert_range _ _

end LeanC.Native.Static.Copy
