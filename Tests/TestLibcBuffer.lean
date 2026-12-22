import LeanC.Native.PointerConstruction

/-!
For a byte search, does a single indexed source read suffice at every
visited position, even when the search starts inside the allocation?
Use the existing pointer rule on a U8 heap slice. A target witness must
realize all positions in one memory, and the result encoding must preserve
the exact offset while distinguishing a miss from the first position.

This experiment concerns initialized, nonvolatile U8 allocations on the
x86-64 target. It does not assume a right to inspect arbitrary C objects.
-/

namespace Tests.LibcBuffer

open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native
open LeanC.Native.Heap LeanC.Native.Aggregate

abbrev byte := ScalarDecl.integer (.fixed .u8)

variable {h : CHeap scalarTarget} {count : Int} {n start : Nat}
    (ref : CDynamicMemoryBlock h ⟨byte, count⟩) (xs : Fin n → Int)

/-- Only the slice is known. A prefix or suffix of the same allocation
may still be uninitialized. -/
def contents (start : Nat) : Contents := fun id j =>
  if inside : id = ref.id ∧ start ≤ j ∧ j - start < n then
    some (xs ⟨j - start, inside.2.2⟩)
  else none

theorem known (start : Nat) (i : Fin n) :
    contents ref xs start ref.id (start + i.val) = some (xs i) := by
  simp [contents, i.isLt]

theorem valid (start : Nat) (range : ∀ i, InRange .u8 (xs i)) :
    ValidContents h (contents ref xs start) := by
  intro d k other j z entry
  unfold contents at entry
  split at entry
  · rename_i inside
    have live := other.live
    rw [inside.1, ref.live] at live
    cases live
    cases entry
    exact range _
  · contradiction

def input (fits : start + n ≤ count.toNat) (range : ∀ i, InRange .u8 (xs i))
    (i : Fin n) : Heap.Input byte where
  heap := h
  count := count
  ref := ref
  contents := contents ref xs start
  index := ↑(start + i.val)
  value := xs i
  read := read_some.mpr ⟨⟨start + i.val, by omega⟩, rfl, known ref xs start i⟩
  range := range i

variable (fits : start + n ≤ count.toNat) (range : ∀ i, InRange .u8 (xs i))

abbrev scope := [CPointerType byte.type, CUInt64Type, CInt32Type]
def bindings (i : Fin n) : IntegerBindings := fun j =>
  if j = 1 then some (.u64, i.val) else none

def base : CVarRef (ScopedDraft scope) (CPointerType byte.type) := ⟨0,rfl⟩
def index : IntegerTerm (ScopedDraft scope) (.fixed .u64) := .temp ⟨1,rfl⟩
def path := (Pointer.var (d := byte) base).add (.integer index)
abbrev limits := ((ScopedDraft.empty scope).requiring (.time TimeComplexity_O1)).requiring
  (.memory MemoryComplexity_O1)

/-- The live generation supplies the size bound for the unsigned index.
No read certificate is needed or supplied for an empty search. -/
theorem prepared [Nonempty (Fin n)] :
    Pointer.PreparedRead limits path bindings (fun _ => start) (input ref xs fits range) := by
  obtain ⟨allocation⟩ := h.valid _ _ ref.live
  have layout : scalarLayout byte = allocation.layout := Option.some.inj allocation.layoutOf
  have bound := allocation.fits
  rw [← layout] at bound
  change count.toNat * 1 ≤ 18446744073709551615 at bound
  let ix : CheckedInteger (ScopedDraft scope) bindings (.fixed .u64) (fun i : Fin n => i.val) :=
    .temp _ ⟨1,rfl⟩ (fun _ => rfl) (fun i => by
      change 0 ≤ (i.val : Int) ∧ (i.val : Int) < 18446744073709551616
      omega)
  apply path.prepareReadConstant
  · apply path.defineAt
    intro i
    simp only [input, Int.toNat_natCast]
    exact ⟨_, .add (.var (by omega)) (.checked ix i) (by omega) (by omega)⟩
  · exact fun _ => valid ref xs start range

/-- Reuse the delivered Clight read for every index. -/
def readElement [Nonempty (Fin n)] (fits : start + n ≤ count.toNat)
    (range : ∀ i, InRange .u8 (xs i)) :=
  ((prepared ref xs fits range).covered (fun _ => n) .nil).deliver

open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Globalenvs CompCert4Lean.Common.Events

def address (b : block) (start : Nat) (result : Option (Fin n)) : val :=
  match result with
  | none => Vnullptr
  | some i => ptrValue byte b (start + i.val)

theorem address_null (b : block) (result : Option (Fin n)) :
    address b start result = Vnullptr ↔ result = none := by
  cases result
  · exact iff_of_true rfl rfl
  · constructor <;> intro e <;> cases e

variable {ids : Blocks} {m : mem}

include fits in
theorem address_injective (world : Realizes h ids m) :
    Function.Injective (address (n := n) (ids ref.id) start) := by
  intro a b eq
  cases a <;> cases b
  · rfl
  · cases eq
  · cases eq
  · rename_i i j
    have same := (world.alias_iff ref ref (i := start + i.val) (j := start + j.val)
      (by omega) (by omega)).mp eq
    exact congrArg some (Fin.ext (Nat.add_left_cancel same.2))

include fits in
theorem load (world : Realizes h ids m)
    (agree : Agrees h (contents ref xs start) ids m) (i : Fin n) :
    Mem.loadv .Mint8unsigned m (address (ids ref.id) start (some i)) =
      some (scalarDatum byte.kind (xs i)) := by
  let j : Fin count.toNat := ⟨start + i.val, by omega⟩
  have init := agree ref j (known ref xs start i)
  rw [address, ptrValue, Mem.loadv, world.unsigned ref (by omega)]
  exact init.load

include fits range in
/-- Transfer both matches and earlier mismatches. Comparing the target
datum requires that the needle has already been converted to a byte. -/
theorem load_eq_iff (world : Realizes h ids m)
    (agree : Agrees h (contents ref xs start) ids m) (i : Fin n)
    {z : Int} (needle : InRange .u8 z) :
    Mem.loadv .Mint8unsigned m (address (ids ref.id) start (some i)) =
      some (scalarDatum byte.kind z) ↔ xs i = z := by
  rw [load ref xs fits world agree i, Option.some.injEq]
  constructor
  · intro eq
    have decoded := congrArg (readBack byte.kind) eq
    rw [read_back (k := byte.kind) (range i), read_back (k := byte.kind) needle] at decoded
    exact Option.some.inj decoded
  · exact congrArg _

include fits range in
/-- One initial memory works simultaneously for all positions. No
dereference is required when n = 0. -/
theorem coverage (ge : Senv.t) (initial : mem) :
    let blocks := frameBlock initial.nextblock
    let encode := address (n := n) (blocks ref.id) start
    ∃ m, Realizes h blocks m ∧ Agrees h (contents ref xs start) blocks m ∧
      Function.Injective encode ∧ ∀ i,
        Mem.loadv .Mint8unsigned m (encode (some i)) = some (scalarDatum byte.kind (xs i)) := by
  obtain ⟨m, world, agree⟩ := (contents_iff ge initial).mp (valid ref xs start range)
  exact ⟨m, world, agree, address_injective ref fits world, load ref xs fits world agree⟩

end Tests.LibcBuffer
