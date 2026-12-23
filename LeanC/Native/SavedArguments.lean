import LeanC.Contract.Arguments
import LeanC.Native.Traversal
import LeanC.Native.PointerValidity

/-! Preservation for variable arguments. The source call selects slots.
The caller's environment gives them their values once, independently of
the choice of callee and of any permissions needed to read the heap. -/
namespace LeanC.Native.SavedArguments
open LeanC.Contracts.Arguments
open LeanC LeanC.Native LeanC.Native.Resource LeanC.Native.Parameters LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native.Heap
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- A type correspondence for saved arguments. The source declaration
retains the pointee qualification, which is erased in Clight. This
relation by itself grants no permission to access any pointee. -/
inductive Represents : Type → Ctypes.type → Prop where
  | scalar (d : ScalarDecl) : Represents d.type (scalarExprType d)
  | pointer : Represents (CPointerType CVoidType) voidPtr
  | readOnly : Represents (CPointerType (CTypeQualificationConst CVoidType)) voidPtr

/-- Check each source variable at its original slot against one register.
A nonvariable operand needs an independent evaluation proof. -/
def argumentsMatch : List (Type × Option Nat) → List expr → List Ctypes.type → Prop
  | [], [], [] => True
  | (a,some i) :: rest, arg :: args, t :: ts =>
    Represents a t ∧ arg = .Etempvar (tempId i) t ∧ argumentsMatch rest args ts
  | _, _, _ => False

def saved (le : temp_env) : List (Type × Option Nat) → List val → Prop
  | [], [] => True
  | (_,some i) :: rest, v :: vs => PTree.get (tempId i) le = some v ∧ saved le rest vs
  | _, _ => False

/-- This argument rule works for arbitrary slot order and repetition.
The source variables select the slots. The bindings supply both the types
and the values used by Clight. -/
theorem saved_exact {ge : genv} {e : env} {le : temp_env} {m : mem}
    {vars : List (Type × Option Nat)} {args : List expr}
    (ps : List Binding) (matchArgs : argumentsMatch vars args (ps.map Binding.type))
    (held : saved le vars (actuals ps)) :
    ExactArgs ge e le m args (ps.map Binding.type) (actuals ps) := by
  induction ps generalizing vars args with
  | nil =>
    cases vars with
    | nil => cases args <;> first | exact ExactArgs.nil | contradiction
    | cons head tail =>
      obtain ⟨ty,_|i⟩ := head <;> contradiction
  | cons a ps ih =>
    cases vars with
    | nil => contradiction
    | cons head tail =>
      obtain ⟨ty,_|i⟩ := head
      · contradiction
      cases args with
      | nil => contradiction
      | cons arg args =>
        obtain ⟨_,eq,more⟩ := matchArgs
        subst arg
        exact .cons (temp_exact a.type held.1) (a.self_cast m) (ih more held.2)

variable {scope : List Type} {α : Type} [IsCType α]
    {call : CExpr (ScopedDraft scope) α} {frame : Frame}
    {ids : Blocks} {le : temp_env} {j : Nat}

/-- The caller's integer and pointer maps describe the same temporaries.
Unbound slots and temporaries outside the source scope are unconstrained. -/
structure Matches (scope : List Type) (frame : Frame) (ids : Blocks) (le : temp_env) : Prop where
  integers : IntegerMatches (frame.integers.inScope scope) le
  pointers : ∀ i b off, i < scope.length → frame.pointers i = some (b,off) →
    PTree.get (tempId i) le = some (.Vptr (ids b) (sizeWord off))

/-- Every source frame has a realizing environment.
Extend the existing integer initialization without disturbing its slots. -/
theorem matches_exists (scope : List Type) (frame : Frame) (ids : Blocks) :
    ∃ le, Matches scope frame ids le := by
  suffices ∀ k, ∃ le, IntegerMatches (frame.integers.inScope scope) le ∧
      ∀ i b off, i < k → frame.pointers i = some (b,off) →
        PTree.get (tempId i) le = some (.Vptr (ids b) (sizeWord off)) by
    obtain ⟨le,ints,ptrs⟩ := this scope.length
    exact ⟨le,ints,ptrs⟩
  intro k
  induction k with
  | zero => exact ⟨_,frame.integers.initialized scope,fun i _ _ lt => (Nat.not_lt_zero i lt).elim⟩
  | succ k ih =>
    obtain ⟨le,ints,ptrs⟩ := ih
    cases ptr : frame.pointers k with
    | none =>
      refine ⟨le,ints,?_⟩
      intro i b off hi p
      rcases Nat.lt_or_eq_of_le (Nat.le_of_lt_succ hi) with lt|rfl
      · exact ptrs i b off lt p
      · simp [ptr] at p
    | some pair =>
      obtain ⟨b,off⟩ := pair
      refine ⟨PTree.set (tempId k) (.Vptr (ids b) (sizeWord off)) le,?_,?_⟩
      · intro i kind x found
        have ne : i ≠ k := by
          rintro rfl
          have disjoint := frame.separate i
          simp [ptr,(IntegerBindings.inScope_slot found).2] at disjoint
        exact (PTree.gso _ _ fun eq => ne (tempId_injective eq)).trans (ints i kind x found)
      · intro i b' off' hi p
        rcases Nat.lt_or_eq_of_le (Nat.le_of_lt_succ hi) with lt|rfl
        · exact (PTree.gso _ _ fun eq => Nat.ne_of_lt lt (tempId_injective eq)).trans (ptrs i b' off' lt p)
        · obtain ⟨rfl,rfl⟩ := Prod.mk.inj (Option.some.inj (ptr.symm.trans p))
          exact PTree.gss _ _ _

def ValueAt (le : temp_env) (call : CExpr (ScopedDraft scope) α) (j : Nat) (v : val) : Prop :=
  ∃ ty i, slotAt call j = some (ty,some i) ∧ PTree.get (tempId i) le = some v

theorem Matches.integer {kind : IntKind} {z : Int} (env : Matches scope frame ids le)
    (arg : IntegerAt frame call j kind z) : ValueAt le call j (intValue kind z) := by
  obtain ⟨i,slot,found,_⟩ := arg
  have lt := (List.getElem?_eq_some_iff.mp (slotAt_declared slot)).choose
  exact ⟨_,i,slot,env.integers i kind z (by simp [IntegerBindings.inScope,lt,found])⟩

variable {h : CHeap scalarTarget} {count count' : Int}
    {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩}
    {other : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count'⟩}
    {start off n : Nat} {needle : Int} {m : mem}

theorem Matches.pointer (env : Matches scope frame ids le)
    (arg : PointerAt frame call j ref start) :
    ValueAt le call j (.Vptr (ids ref.id) (sizeWord start)) := by
  obtain ⟨i,slot,found,_⟩ := arg
  have lt := (List.getElem?_eq_some_iff.mp (slotAt_declared slot)).choose
  exact ⟨_,i,slot,env.pointers i _ _ lt found⟩

/-- A different live allocation or offset cannot give the same saved
argument. This also covers one-past addresses of empty slices. -/
theorem Matches.pointer_iff (env : Matches scope frame ids le)
    (arg : PointerAt frame call j ref start)
    (world : Realizes h ids m) (inside : off ≤ count'.toNat) :
    ValueAt le call j (.Vptr (ids other.id) (sizeWord off)) ↔ ref.id = other.id ∧ start = off := by
  have held := env.pointer arg
  constructor
  · rintro ⟨_,i,slot,value⟩
    obtain ⟨_,k,source,read⟩ := held
    obtain rfl : k = i := Option.some.inj (congrArg Prod.snd (Option.some.inj (source.symm.trans slot)))
    obtain ⟨_,_,_,bound⟩ := arg
    apply (world.alias_iff ref other bound inside).mp
    simpa [ptrValue,offset,show stride LibcBuffer.byte = 1 from rfl] using
      Option.some.inj (read.symm.trans value)
  · rintro ⟨same,rfl⟩
    rw [← same]
    exact held

/-- Slot-wise evidence suffices for the complete list, regardless of
arity, repetition or how many operands use pointers. -/
theorem saved_of_values {vs : List val} (len : (slots call).length = vs.length)
    (held : ∀ j v, vs[j]? = some v → ValueAt le call j v) :
    saved le (slots call) vs := by
  unfold ValueAt slotAt at held
  generalize slots call = vars at *
  induction vs generalizing vars with
  | nil =>
    obtain rfl := List.eq_nil_of_length_eq_zero len
    trivial
  | cons v vs ih =>
    obtain ⟨ty,i,slot,read⟩ := held 0 v rfl
    cases vars with
    | nil => contradiction
    | cons head vars =>
      obtain rfl : head = (ty,some i) := Option.some.inj slot
      exact ⟨read,ih vars (Nat.succ.inj len) (fun j => held (j+1))⟩

private theorem saved_three {x y z : val} (len : (slots call).length = 3)
    (a : ValueAt le call 0 x) (b : ValueAt le call 1 y) (c : ValueAt le call 2 z) :
    saved le (slots call) [x,y,z] := by
  apply saved_of_values len
  rintro (_|_|_|j) v eq
  · cases eq; exact a
  · cases eq; exact b
  · cases eq; exact c
  · contradiction

theorem Matches.search (env : Matches scope frame ids le)
    (args : Search frame call ref start needle n) :
    saved le (slots call) (LibcFunction.arguments (ids ref.id) start n needle) :=
  saved_three args.2.2.2 (env.pointer args.1) (env.integer args.2.1) (env.integer args.2.2.1)

theorem Matches.compare (env : Matches scope frame ids le)
    (args : Compare frame call ref start other off n) :
    saved le (slots call) (LibcMemcmp.arguments (ids ref.id) (ids other.id) start off n) :=
  saved_three args.2.2.2 (env.pointer args.1) (env.pointer args.2.1) (env.integer args.2.2.1)

end LeanC.Native.SavedArguments
