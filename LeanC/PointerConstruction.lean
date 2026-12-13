import LeanC.HeapSource
import LeanC.ControlConstruction

namespace LeanC.Native.Heap
open LeanC.Clight LeanC.Clight.IntegerModel
variable {Γ : Type u} [CContext Γ] {d : ScalarDecl}

/-- Evidence on the original pointer expression. Pointer addition can
nest on either side of a conditional. Each guard and displacement can
itself have short-circuit control. -/
inductive Pointer (d : ScalarDecl) : CExpr Γ (CPointerType d.type) → Type (u+1) where
  | var (r : CVarRef Γ (CPointerType d.type)) : Pointer d (.var r)
  | add {src : CExpr Γ (CPointerType d.type)} {sz sg} {ix : CExpr Γ (CIntType sz sg)}
      (base : Pointer d src) (delta : Control ix) : Pointer d (.ptrAdd src ix rfl)
  | tern {sz sg} {g : CExpr Γ (CIntType sz sg)} {l r : CExpr Γ (CPointerType d.type)}
      (guard : Control g) (yes : Pointer d l) (no : Pointer d r) : Pointer d (.tern g l r)

namespace Pointer

variable {a : CExpr Γ (CPointerType d.type)} {path : Pointer d a}
    {bindings : IntegerBindings} {count start pos tests : Nat}

/-- Require a property of the selected pointer slot. This uses the existing
guard judgment, so the skipped arm needs no initialized pointer. -/
def atRoot : {a : CExpr Γ (CPointerType d.type)} → Pointer d a → IntegerBindings →
    (CVarRef Γ (CPointerType d.type) → Prop) → Prop
  | _, .var r, _, P => P r
  | _, .add base _, b, P => base.atRoot b P
  | _, .tern guard y n, b, P =>
    (guard.takes b true → y.atRoot b P) ∧ (guard.takes b false → n.atRoot b P)

theorem atRoot_all {P : CVarRef Γ (CPointerType d.type) → Prop} (all : ∀ r, P r) :
    path.atRoot bindings P := by
  induction path with
  | var r => exact all r
  | add _ _ ih => exact ih
  | tern _ _ _ y n => exact ⟨fun _ => y,fun _ => n⟩

theorem atRoot_map₂ {P Q R : CVarRef Γ (CPointerType d.type) → Prop}
    (hp : path.atRoot bindings P) (hq : path.atRoot bindings Q) (f : ∀ r, P r → Q r → R r) :
    path.atRoot bindings R := by
  induction path with
  | var r => exact f r hp hq
  | add _ _ ih => exact ih hp hq
  | tern _ _ _ y n => exact ⟨fun h => y (hp.1 h) (hq.1 h),fun h => n (hp.2 h) (hq.2 h)⟩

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
  | yes {sz sg} {g : CExpr Γ (CIntType sz sg)} {l r : CExpr Γ (CPointerType d.type)}
      {c : Control g} {y : Pointer d l} {n : Pointer d r} {x : Int} {i t u : Nat}
      (test : Control.EvalIn bindings c x t) (nz : x ≠ 0)
      (arm : EvalIn bindings count start y i u) :
      EvalIn bindings count start (.tern c y n) i (t + 1 + u)
  | no {sz sg} {g : CExpr Γ (CIntType sz sg)} {l r : CExpr Γ (CPointerType d.type)}
      {c : Control g} {y : Pointer d l} {n : Pointer d r} {i t u : Nat}
      (test : Control.EvalIn bindings c 0 t) (arm : EvalIn bindings count start n i u) :
      EvalIn bindings count start (.tern c y n) i (t + 1 + u)

/-- A defined path selects exactly one slot, even with nested tests. -/
theorem EvalIn.root (run : EvalIn bindings count start path pos tests) :
    ∃ r, ∀ P, path.atRoot bindings P ↔ P r := by
  induction run with
  | var r => exact ⟨_,fun _ => Iff.rfl⟩
  | add _ _ _ _ ih => exact ih
  | yes test nz _ ih =>
    obtain ⟨r,h⟩ := ih
    exact ⟨r,fun P => by simp [atRoot,test.takes_iff,nz,h]⟩
  | no test _ ih =>
    obtain ⟨r,h⟩ := ih
    exact ⟨r,fun P => by simp [atRoot,test.takes_iff,h]⟩

theorem EvalIn.unique {j s : Nat} (run : EvalIn bindings count start path pos tests)
    (other : EvalIn bindings count start path j s) : pos = j ∧ tests = s := by
  induction run generalizing j s with
  | var => cases other; exact ⟨rfl,rfl⟩
  | add _ d _ _ ih =>
    cases other with
    | add e d' _ _ => have := ih e; have := d.unique d'; omega
  | yes t nz _ ih =>
    cases other with
    | yes t' _ e => have := ih e; have := t.unique t'; omega
    | no t' _ => exact (nz (t.unique t').1).elim
  | no t _ ih =>
    cases other with
    | yes t' nz _ => exact (nz (t'.unique t).1).elim
    | no t' e => have := ih e; have := t.unique t'; omega

section Choice
variable {gs gb sz sg} {g : CExpr Γ (CIntType gs gb)} {l r : CExpr Γ (CIntType sz sg)}
    {slot : CVarRef Γ (CPointerType d.type)} {guard : Control g} {yes : Control l} {no : Control r}

/-- Moving the choice from the offset to the two addresses preserves
definedness, the position and the number of tests in both directions. -/
theorem eval_choice (wide : promoteInt (.ofCType sz sg) = .ofCType sz sg) :
    EvalIn bindings count start (.tern guard (.add (.var slot) yes) (.add (.var slot) no)) pos tests ↔
      EvalIn bindings count start (.add (.var slot) (.tern guard yes no wide)) pos tests := by
  constructor
  · intro run
    cases run with
    | yes test nz arm =>
      cases arm with
      | add base arg step inside =>
        cases base with
        | var ok =>
          simpa only [Nat.zero_add,Nat.add_assoc,Nat.add_comm 1] using
            (EvalIn.add (.var ok) (.yes test nz arg) step inside)
    | no test arm =>
      cases arm with
      | add base arg step inside =>
        cases base with
        | var ok =>
          simpa only [Nat.zero_add,Nat.add_assoc,Nat.add_comm 1] using
            (EvalIn.add (.var ok) (.no test arg) step inside)
  · intro run
    cases run with
    | add base arg step inside =>
      cases base with
      | var ok =>
        obtain ⟨x,t,u,test,active,eq⟩ := (Control.eval_iff _ _ _ _).mp arg
        rw [eq,Nat.zero_add,Nat.add_comm u,← Nat.add_assoc]
        by_cases h : x = 0
        · rw [h] at test
          rw [ite_eq_left h] at active
          simpa only [Nat.zero_add] using (EvalIn.no test (.add (.var ok) active step inside))
        · rw [ite_eq_right h] at active
          simpa only [Nat.zero_add] using (EvalIn.yes test h (.add (.var ok) active step inside))

/-- Standard source bounds agree. Extra resource models can distinguish
the evaluation order, so each construction still needs its own proof. -/
theorem choice_costs (slot : CVarRef Γ (CPointerType d.type))
    (g : CExpr Γ (CIntType gs gb)) (l r : CExpr Γ (CIntType sz sg)) (n : Nat) :
    let a := CExpr.tern g (.ptrAdd (.var slot) l rfl) (.ptrAdd (.var slot) r rfl)
    let b := CExpr.ptrAdd (.var slot) (.tern g l r) rfl
    exprTimeFn a n = exprTimeFn b n ∧ exprMemFn a n = exprMemFn b n := by
  simp only [exprTimeFn,exprMemFn,Nat.max_def,Nat.zero_le,ite_true,and_true]
  split <;> split <;> omega
end Choice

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
  | yes test nz _ ih => exact .yes test.inScope nz ih
  | no test _ ih => exact .no test.inScope ih

theorem EvalIn.root_inScope (run : EvalIn bindings count start p pos tests)
    (P : CVarRef (ScopedDraft scope) (CPointerType d.type) → Prop) :
    p.atRoot (bindings.inScope scope) P ↔ p.atRoot bindings P := by
  induction run with
  | var => rfl
  | add _ _ _ _ ih => exact ih
  | yes test nz _ ih => simpa [atRoot,test.inScope.takes_iff,test.takes_iff,nz] using ih
  | no test _ ih => simpa [atRoot,test.inScope.takes_iff,test.takes_iff] using ih

theorem constant (p : Pointer d ptr) (n : Nat) :
    exprTimeFn ptr n = exprTimeFn ptr 0 ∧ exprMemFn ptr n = 0 := by
  induction p with
  | var => exact ⟨rfl,rfl⟩
  | add _ delta ih =>
    obtain ⟨t,m⟩ := delta.constant n
    simp only [exprTimeFn,exprMemFn,ih.1,ih.2,t,m,Nat.max_self,and_self]
  | tern guard _ _ y z =>
    obtain ⟨gt,gm⟩ := guard.constant n
    simp only [exprTimeFn,exprMemFn,gt,gm,y.1,y.2,z.1,z.2,Nat.max_self,and_self]

open CExpr (Usage)

/-- Refine the general LeanC charge using the same guards as evaluation. -/
def pathCost (b : IntegerBindings) (size : Nat) :
    {a : CExpr Γ (CPointerType d.type)} → Pointer d a → Usage
  | _, .var _ => .unit
  | _, .add base delta => ((base.pathCost b size).seq (delta.pathCost b size)).seq .unit
  | _, .tern guard y n => (guard.pathCost b size).seq
      ((Control.whenTaken b guard true (y.pathCost b size)).branch
        (Control.whenTaken b guard false (n.pathCost b size)))

theorem pathCost_subset (b : IntegerBindings) (size : Nat) (p : Pointer d a) {t m : Nat}
    (path : p.pathCost b size t m) : a.usage size t m := by
  induction p generalizing t m with
  | var => exact path
  | add _ delta ih =>
    obtain ⟨_,_,_,_,⟨_,_,_,_,base,arg,rfl,rfl⟩,unit,rfl,rfl⟩ := path
    exact ⟨_,_,_,_,⟨_,_,_,_,ih base,delta.pathCost_subset b size arg,rfl,rfl⟩,unit,rfl,rfl⟩
  | tern guard _ _ y n =>
    obtain ⟨_,_,_,_,test,⟨_,_,_,_,arm,unit,rfl,rfl⟩,rfl,rfl⟩ := path
    refine ⟨_,_,_,_,guard.pathCost_subset b size test,⟨_,_,_,_,?_,unit,rfl,rfl⟩,rfl,rfl⟩
    exact arm.elim (fun h => .inl (y h.2)) (fun h => .inr (n h.2))

theorem EvalIn.exactPath (run : EvalIn bindings count start p pos tests) :
    ∃ w, ∀ size, p.pathCost bindings size = Usage.exactCost w 0 := by
  induction run with
  | var => exact ⟨1,fun _ => rfl⟩
  | add _ delta _ _ ih =>
    obtain ⟨w,h⟩ := ih
    obtain ⟨u,f⟩ := delta.exactPath
    refine ⟨w+u+1,fun size => ?_⟩
    erw [pathCost,h,f,Usage.unit,Usage.seq_exact,Usage.seq_exact] <;> rfl
  | yes test nz _ arm => exact test.exactYes nz test.exactPath arm
  | no test _ arm => exact test.exactNo test.exactPath arm

theorem EvalIn.path_bounds (run : EvalIn bindings count start p pos tests) (size : Nat) :
    (p.pathCost bindings size).Fits ((ptr.resource CExpr.work).val size)
      ((ptr.resource CExpr.scratch).val size) := by
  obtain ⟨w,h⟩ := run.exactPath
  exact ⟨⟨w,0,by rw [h]; exact ⟨rfl,rfl⟩⟩,fun path =>
    (ptr.resource_fits size).2 (p.pathCost_subset bindings size path)⟩

/-- The path is rooted in a pointer slot, outside the supplied integer
bindings. Every intermediate offset stays in the live generation.
The user never needs to choose target addresses or destinations. -/
structure Defined (p : Pointer d ptr) (env : I → IntegerBindings)
    {heap : I → CHeap scalarTarget} {len : I → Int}
    (_ref : ∀ i, CDynamicMemoryBlock (heap i) ⟨d,len i⟩) (first atPos : I → Nat) : Prop where
  domain : Nonempty I
  separate : ∀ i, p.atRoot (env i) (fun r => env i r.toNat = none)
  run : ∀ i, ∃ n, EvalIn (env i) (len i).toNat (first i) p (atPos i) n

theorem defineAt [Nonempty I] (p : Pointer d ptr)
    (ref : ∀ i, CDynamicMemoryBlock (heap i) ⟨d,len i⟩)
    (run : ∀ i, ∃ n, EvalIn (env i) (len i).toNat (first i) p (atPos i) n)
    (separate : ∀ i, p.atRoot (env i) (fun r => env i r.toNat = none) := by intro; rfl) :
    Defined p env ref first atPos := ⟨inferInstance,separate,run⟩

/-- Only the two selected roots need simultaneous bindings. If they
use one slot it has one generation and one starting element. The final
positions, tests and displacements can still differ. -/
def RootsAgree (p : Pointer d ptr) (env : I → IntegerBindings)
    (ref : ∀ i, CDynamicMemoryBlock (heap i) ⟨d,len i⟩) (first : I → Nat)
    {addr : CExpr (ScopedDraft scope) (CPointerType d.type)}
    (q : Pointer d addr) {otherLen : I → Int}
    (other : ∀ i, CDynamicMemoryBlock (heap i) ⟨d,otherLen i⟩) (start : I → Nat) (i : I) :=
  p.atRoot (env i) fun r => q.atRoot (env i) fun s =>
    r.toNat = s.toNat → (ref i).id = (other i).id ∧ first i = start i

theorem sameOrigin (p : Pointer d ptr) (env : I → IntegerBindings)
    (ref : ∀ i, CDynamicMemoryBlock (heap i) ⟨d,len i⟩) (first : I → Nat)
    {addr : CExpr (ScopedDraft scope) (CPointerType d.type)} (q : Pointer d addr) :
    ∀ i, p.RootsAgree env ref first q ref first i :=
  fun _ => atRoot_all fun _ => atRoot_all fun _ _ => ⟨rfl,rfl⟩

/-- A pointwise derivation can be composed on a guard's restricted
domain. Only the final construction requires an inhabited domain. -/
abbrev Computes (path : Pointer d ptr) (env : I → IntegerBindings)
    (count start pos tests : I → Nat) : Prop :=
  ∀ i, EvalIn (env i) (count i) (start i) path (pos i) (tests i)

namespace Computes
variable {count start pos tests : I → Nat} {x : I → Int} {m : I → Nat}
    {sz sg} {g : CExpr (ScopedDraft scope) (CIntType sz sg)} {c : Control g}

def pointer (_ : Computes p env count start pos tests) : Pointer d ptr := p

theorem var (r : CVarRef (ScopedDraft scope) (CPointerType d.type))
    (within : ∀ i, start i ≤ count i) :
    Computes (.var r) env count start start (fun _ => 0) :=
  fun i => .var (within i)

/-- Compute the new position from the operands. No wraparound or
out-of-array intermediate value can be hidden by a later subtraction. -/
theorem add (base : Computes p env count start pos tests) (delta : Control.Computes c env x m)
    (within : ∀ i, 0 ≤ (pos i : Int) + x i ∧ (pos i : Int) + x i ≤ (count i : Int)) :
    Computes (.add p c) env count start (fun i => ((pos i : Int) + x i).toNat)
      (fun i => tests i + m i) := by
  intro i
  exact .add (base i) (delta i) (Int.toNat_of_nonneg (within i).1).symm
    (Int.toNat_le.mpr (within i).2)

theorem tern {l r : CExpr (ScopedDraft scope) (CPointerType d.type)}
    {y : Pointer d l} {n : Pointer d r}
    {yes ty : {i // x i ≠ 0} → Nat} {no tn : {i // x i = 0} → Nat}
    (guard : Control.Computes c env x m)
    (positive : Computes y (fun i => env i.val) (fun i => count i.val) (fun i => start i.val) yes ty)
    (zero : Computes n (fun i => env i.val) (fun i => count i.val) (fun i => start i.val) no tn) :
    Computes (.tern c y n) env count start
      (fun i => if h : x i = 0 then no ⟨i,h⟩ else yes ⟨i,h⟩)
      (fun i => m i + 1 + (if h : x i = 0 then tn ⟨i,h⟩ else ty ⟨i,h⟩)) := by
  intro i
  have test := guard i
  by_cases h : x i = 0
  · rw [h] at test
    simp only [dite_eq_left h]
    exact .no test (zero ⟨i,h⟩)
  · simp only [dite_eq_right h]
    exact .yes test h (positive ⟨i,h⟩)

theorem define [Nonempty I] (h : Computes p env (fun i => (len i).toNat) first atPos tests)
    (ref : ∀ i, CDynamicMemoryBlock (heap i) ⟨d,len i⟩)
    (separate : ∀ i, p.atRoot (env i) (fun r => env i r.toNat = none) := by intro; rfl) :
    Defined p env ref first atPos :=
  p.defineAt ref (fun i => ⟨_,h i⟩) separate

end Computes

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
