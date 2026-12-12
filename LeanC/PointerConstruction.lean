import LeanC.HeapSource
import LeanC.ControlConstruction

namespace LeanC.Native.Heap
open LeanC.Clight LeanC.Clight.IntegerModel
variable {Γ : Type u} [CContext Γ] {d : ScalarDecl}

/-- Evidence on the original pointer expression. Pointer addition can
nest, and each integer operand may itself have short-circuit control. -/
inductive Pointer (d : ScalarDecl) : CExpr Γ (CPointerType d.type) → Type (u+1) where
  | var (r : CVarRef Γ (CPointerType d.type)) : Pointer d (.var r)
  | add {src : CExpr Γ (CPointerType d.type)} {sz sg} {ix : CExpr Γ (CIntType sz sg)}
      (base : Pointer d src) (delta : Control ix) : Pointer d (.ptrAdd src ix rfl)

namespace Pointer

variable {a : CExpr Γ (CPointerType d.type)} {path : Pointer d a}
    {bindings : IntegerBindings} {count start pos tests : Nat}

def root : {a : CExpr Γ (CPointerType d.type)} → Pointer d a → CVarRef Γ (CPointerType d.type)
  | _, .var r => r
  | _, .add base _ => base.root

/-- Every intermediate position, including the starting pointer, must
belong to the same array or be exactly one past it. -/
inductive EvalIn (bindings : IntegerBindings) (count start : Nat) :
    {a : CExpr Γ (CPointerType d.type)} → Pointer d a → Nat → Nat → Prop where
  | var {r : CVarRef Γ (CPointerType d.type)} (ok : start ≤ count) :
      EvalIn bindings count start (.var r) start 0
  | add {src : CExpr Γ (CPointerType d.type)} {sz sg} {ix : CExpr Γ (CIntType sz sg)}
      {base : Pointer d src} {delta : Control ix} {i j : Nat} {x : Int} {l r : Nat}
      (left : EvalIn bindings count start base i l)
      (right : Control.EvalIn bindings delta x r)
      (shift : (i : Int) + x = (j : Int)) (inside : j ≤ count) :
      EvalIn bindings count start (.add base delta) j (l + r)

theorem add_domain {sz sg} {ix : CExpr Γ (CIntType sz sg)} {delta : Control ix}
    {r : CVarRef Γ (CPointerType d.type)} :
    (∃ j, EvalIn bindings count start (.add (.var r) delta) j tests) ↔
    start ≤ count ∧ ∃ x, Control.EvalIn bindings delta x tests ∧
      0 ≤ (start : Int) + x ∧ (start : Int) + x ≤ (count : Int) := by
  constructor
  · rintro ⟨j, ev⟩
    cases ev with
    | add base right shift inside =>
      cases base with
      | var ok =>
        rw [Nat.zero_add]
        exact ⟨ok,_,right,by omega,by omega⟩
  · rintro ⟨ok,x,right,lo,hi⟩
    refine ⟨((start : Int) + x).toNat, ?_⟩
    simpa only [Nat.zero_add] using
      (EvalIn.add (base := .var r) (j := ((start : Int) + x).toNat) (.var ok) right
        (by omega) (by omega))

variable {scope : List Type} {ctx : ScopedDraft scope} {I : Type v}
    {ptr : CExpr (ScopedDraft scope) (CPointerType d.type)} {p : Pointer d ptr}
    {env : I → IntegerBindings} {first atPos : I → Nat}
    {heap : I → CHeap scalarTarget} {len : I → Int}
    {ref : ∀ i, CDynamicMemoryBlock (heap i) ⟨d,len i⟩}

/-- The integer environment may have unrelated entries outside the
declared slots. Ignore them for both the target and the source proof. -/
theorem EvalIn.inScope (run : EvalIn bindings count start p pos tests) :
    EvalIn (bindings.inScope scope) count start p pos tests := by
  induction run with
  | var ok => exact .var ok
  | add _ delta shift inside ih => exact .add ih delta.inScope shift inside

theorem constant (p : Pointer d ptr) (n : Nat) :
    exprTimeFn ptr n = exprTimeFn ptr 0 ∧ exprMemFn ptr n = 0 := by
  induction p with
  | var => exact ⟨rfl,rfl⟩
  | add _ delta ih =>
    obtain ⟨t,m⟩ := delta.constant n
    simp only [exprTimeFn,exprMemFn,ih.1,ih.2,t,m,Nat.max_self,and_self]

/-- The path is rooted in a pointer slot, outside the supplied integer
bindings. Every intermediate offset stays in the live generation.
The user never needs to choose target addresses or destinations. -/
structure Defined (p : Pointer d ptr) (env : I → IntegerBindings)
    {heap : I → CHeap scalarTarget} {len : I → Int}
    (_ref : ∀ i, CDynamicMemoryBlock (heap i) ⟨d,len i⟩) (first atPos : I → Nat) : Prop where
  domain : Nonempty I
  separate : ∀ i, env i p.root.toNat = none
  run : ∀ i, ∃ n, EvalIn (env i) (len i).toNat (first i) p (atPos i) n

theorem defineAt [Nonempty I] (p : Pointer d ptr)
    (ref : ∀ i, CDynamicMemoryBlock (heap i) ⟨d,len i⟩)
    (run : ∀ i, ∃ n, EvalIn (env i) (len i).toNat (first i) p (atPos i) n)
    (separate : ∀ i, env i p.root.toNat = none := by intro; rfl) :
    Defined p env ref first atPos := ⟨inferInstance,separate,run⟩

structure Prepared (ctx : ScopedDraft scope) (p : Pointer d ptr) (env : I → IntegerBindings)
    {heap : I → CHeap scalarTarget} {len : I → Int}
    (ref : ∀ i, CDynamicMemoryBlock (heap i) ⟨d,len i⟩) (first atPos : I → Nat) : Prop where
  defined : Defined p env ref first atPos
  resources : CExpr.ResourceProof ctx ptr

theorem Defined.prepare (h : Defined p env ref first atPos) (ctx : ScopedDraft scope)
    (resources : CExpr.ResourceProof ctx ptr := by exact sourceResources) :
    Prepared ctx p env ref first atPos := ⟨h,resources⟩

theorem Defined.prepareConstant (h : Defined p env ref first atPos) :
    Prepared (((ScopedDraft.empty scope).requiring (.time TimeComplexity_O1)).requiring
      (.memory MemoryComplexity_O1)) p env ref first atPos :=
  ⟨h,CExpr.constantResources p.constant⟩

structure PreparedRead (ctx : ScopedDraft scope) (p : Pointer d ptr)
    (env : I → IntegerBindings) (first : I → Nat) (input : I → Input d) : Prop where
  defined : Defined p env (fun i => (input i).ref) first (fun i => (input i).index.toNat)
  valid : ∀ i, ValidContents (input i).heap (input i).contents
  resources : CExpr.ResourceProof ctx (.deref ptr)

variable {input : I → Input d}

theorem prepareRead (ctx : ScopedDraft scope) (p : Pointer d ptr) (input : I → Input d)
    (defined : Defined p env (fun i => (input i).ref) first (fun i => (input i).index.toNat))
    (valid : ∀ i, ValidContents (input i).heap (input i).contents)
    (resources : CExpr.ResourceProof ctx (.deref ptr) := by exact sourceResources) :
    PreparedRead ctx p env first input := ⟨defined,valid,resources⟩

theorem prepareReadConstant (p : Pointer d ptr) (input : I → Input d)
    (defined : Defined p env (fun i => (input i).ref) first (fun i => (input i).index.toNat))
    (valid : ∀ i, ValidContents (input i).heap (input i).contents) :
    PreparedRead (((ScopedDraft.empty scope).requiring (.time TimeComplexity_O1)).requiring
      (.memory MemoryComplexity_O1)) p env first input :=
  ⟨defined,valid,CExpr.constantResources fun n =>
    ⟨congrArg Nat.succ (p.constant n).1,(p.constant n).2⟩⟩

/-- Every scalar write needs the same proof for the destination and
the original right operand. This covers both implicit integer conversion
and checked scalar expressions converted to the destination type. -/
structure StoreContract (ctx : ScopedDraft scope) (path : Pointer d ptr)
    {heap : I → CHeap scalarTarget} {len : I → Int}
    (out : ∀ i, CDynamicMemoryBlock (heap i) ⟨d,len i⟩)
    (first : I → Nat) (element : ∀ i, Fin (len i).toNat)
    (contents : I → Contents) (env : I → IntegerBindings)
    {α : Type} [IsCType α] (term : CExpr (ScopedDraft scope) α) : Prop where
  defined : Defined path env out first (fun i => (element i).val)
  valid : ∀ i, ValidContents (heap i) (contents i)
  resources : CExpr.ResourceProof ctx (.deref ptr) (storeRhs term)

theorem StoreContract.written {path : Pointer d ptr}
    {out : ∀ i, CDynamicMemoryBlock (heap i) ⟨d,len i⟩}
    {element : ∀ i, Fin (len i).toNat} {contents : I → Contents}
    {α : Type} [IsCType α] {term : CExpr (ScopedDraft scope) α}
    (h : StoreContract ctx path out first element contents env term) (i : I)
    {x : Int} (range : Aggregate.scalarRange d.kind x) :
    let updated := write (contents i) (out i) (element i) x
    ValidContents (heap i) updated ∧ read? updated (out i) (element i).val = some x :=
  ⟨ValidContents.write (h.valid i) (out i) (element i) range,read_write _ _ _ _⟩

variable {src dst : IntegerDecl} {z : I → Int}
    {dest : CExpr (ScopedDraft scope) (CPointerType (ScalarDecl.integer dst).type)}
    {path : Pointer (.integer dst) dest}
    {out : ∀ i, CDynamicMemoryBlock (heap i) ⟨.integer dst,len i⟩}
    {element : ∀ i, Fin (len i).toNat} {contents : I → Contents}
    {rhs : CheckedInteger (ScopedDraft scope) env src z}

/-- A store needs a live destination and an in-bounds index. The old
cell can be unknown. The proof charges both operands and the write. -/
abbrev PreparedStore (ctx : ScopedDraft scope) (path : Pointer (.integer dst) dest)
    {heap : I → CHeap scalarTarget} {len : I → Int}
    (out : ∀ i, CDynamicMemoryBlock (heap i) ⟨.integer dst,len i⟩)
    (first : I → Nat) (element : ∀ i, Fin (len i).toNat)
    (contents : I → Contents) (rhs : CheckedInteger (ScopedDraft scope) env src z) : Prop :=
  StoreContract ctx path out first element contents env rhs.term.expr

theorem prepareStore (ctx : ScopedDraft scope)
    (defined : Defined path env out first (fun i => (element i).val))
    (valid : ∀ i, ValidContents (heap i) (contents i))
    (rhs : CheckedInteger (ScopedDraft scope) env src z)
    (resources : CExpr.ResourceProof ctx (.deref dest) (storeRhs rhs.term.expr) :=
      by exact sourceResources) :
    PreparedStore ctx path out first element contents rhs := ⟨defined,valid,resources⟩

theorem prepareStoreConstant (defined : Defined path env out first (fun i => (element i).val))
    (valid : ∀ i, ValidContents (heap i) (contents i))
    (rhs : CheckedInteger (ScopedDraft scope) env src z) :
    PreparedStore (((ScopedDraft.empty scope).requiring (.time TimeComplexity_O1)).requiring
      (.memory MemoryComplexity_O1)) path out first element contents rhs :=
  ⟨defined,valid,CExpr.constantAssignment (fun n =>
    ⟨congrArg Nat.succ (path.constant n).1,(path.constant n).2⟩) rhs.term.scalarCost⟩

theorem PreparedStore.written (h : PreparedStore ctx path out first element contents rhs) (i : I) :
    let v := convertInt dst.kind (z i)
    let next := write (contents i) (out i) (element i) v
    ValidContents (heap i) next ∧ read? next (out i) (element i).val = some v :=
  StoreContract.written h i (convert_range dst.kind (z i))

end Pointer
end LeanC.Native.Heap
