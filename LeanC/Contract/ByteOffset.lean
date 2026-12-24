import LeanC.Contract.ByteTransfer

/-! Typed byte-copy operands. Both directions use an increasing cursor.
The reverse offset is computed from the live count and cursor slots. -/
namespace LeanC.ByteOffset
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Heap
open LeanC.LibcBuffer (byte)

abbrev scope := [CPointerType CUInt8Type,CPointerType CUInt8Type,CUInt64Type,CUInt64Type]
abbrev Root := CVarRef (ScopedDraft scope) (CPointerType CUInt8Type)
abbrev Word := IntegerTerm (ScopedDraft scope) (.fixed .u64)

variable {n : Nat}

def bindings (i : Fin n) : IntegerBindings := fun slot =>
  if slot = 2 then some (.u64,i.val) else if slot = 3 then some (.u64,n) else none

def cursor : Word := .temp ⟨2,rfl⟩
def count : Word := .temp ⟨3,rfl⟩

def offset (backward : Bool) : Word :=
  if backward then
    .ring .differenceOp .u64 rfl
      (.ring .differenceOp .u64 rfl count (.literal .u64 1 (by decide))) cursor
  else cursor

def path (backward : Bool) (base : Root) :=
  (Pointer.var (d := byte) base).add (.integer (offset backward))

def cell {scope : List Type} {a : CExpr (ScopedDraft scope) (CPointerType CUInt8Type)}
    (_ : Pointer byte a) : CExpr (ScopedDraft scope) CUInt8Type := .deref a

def dst (backward : Bool) := cell (path backward ⟨0,rfl⟩)
def src (backward : Bool) := cell (path backward ⟨1,rfl⟩)

private theorem subtract {x y : Nat} (bound : x ≤ 18446744073709551615) (le : y ≤ x) :
    ringAt .differenceOp .u64 x y = some (↑(x - y) : Int) := by
  have fits (z : Nat) (h : z ≤ x) : InRange .u64 z := by
    change 0 ≤ (z : Int) ∧ (z : Int) < 18446744073709551616
    omega
  rw [ringAt,convert_preserves (fits x (Nat.le_refl _)),convert_preserves (fits y le)]
  change some (convertInt .u64 ((x : Int) - y)) = _
  rw [← Int.ofNat_sub le,convert_preserves (fits _ (Nat.sub_le _ _))]

theorem evaluate (bound : n ≤ 18446744073709551615) (backward : Bool) (i : Fin n) :
    IntegerTerm.Evaluates (bindings i) (offset backward) (ByteTransfer.index backward i).val := by
  have ic : IntegerTerm.Evaluates (bindings i) cursor i.val := by
    apply IntegerTerm.Evaluates.temp _ rfl
    change 0 ≤ (i.val : Int) ∧ (i.val : Int) < 18446744073709551616
    omega
  cases backward with
  | false => exact ic
  | true =>
    have nc : IntegerTerm.Evaluates (bindings i) count n := by
      apply IntegerTerm.Evaluates.temp _ rfl
      change 0 ≤ (n : Int) ∧ (n : Int) < 18446744073709551616
      omega
    have eq : (ByteTransfer.index true i).val = n - 1 - i.val := by
      simp [ByteTransfer.index,Fin.rev]
      omega
    rw [eq]
    exact .ring _ rfl (.ring _ rfl nc (.literal _ _ _) (subtract (y := 1) bound (by omega))) ic
      (subtract (by omega) (by omega))

variable {h : CHeap scalarTarget} {size : Int} {start : Nat}

theorem address (ref : CDynamicMemoryBlock h ⟨byte,size⟩) (fits : start+n ≤ size.toNat)
    (backward : Bool) (base : Root) (i : Fin n) :
    Pointer.EvalIn (bindings i) size.toNat start (path backward base)
      (start + (ByteTransfer.index backward i).val) 0 := by
  have bound := LibcLimits.extent_bound ref fits
  exact .add (.var (by omega)) (.integer (evaluate (by omega) backward i)) (by omega) (by omega)

def operand (w : Contents) (ref : CDynamicMemoryBlock h ⟨byte,size⟩) (start : Nat)
    (backward : Bool) (base : Root) (i : Fin n) (x : Int) :=
  ∃ j t, Pointer.EvalIn (bindings i) size.toNat start (path backward base) j t ∧
    read? w ref j = some x

theorem operand_iff (w : Contents) (ref : CDynamicMemoryBlock h ⟨byte,size⟩)
    (fits : start+n ≤ size.toNat) (backward : Bool) (base : Root) (i : Fin n) (x : Int) :
    operand w ref start backward base i x ↔
      read? w ref (start + (ByteTransfer.index backward i).val : Nat) = some x := by
  have addr := address ref fits backward base i
  constructor
  · rintro ⟨j,t,p,e⟩
    rwa [(addr.unique p).1]
  · exact fun load => ⟨_,_,addr,load⟩

end LeanC.ByteOffset
