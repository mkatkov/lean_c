import LeanC.ByteScan
import LeanC.Native.PointerConstruction

namespace LeanC.LibcBuffer

open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native
open LeanC.Native.Heap LeanC.Native.Aggregate

variable {h : CHeap scalarTarget} {count : Int} {n start : Nat}
    (ref : CDynamicMemoryBlock h ⟨byte, count⟩) (xs : Fin n → Int)
variable (fits : start + n ≤ count.toNat) (range : ∀ i, InRange .u8 (xs i))

open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Globalenvs CompCert4Lean.Common.Events

def address (b : block) (start : Nat) (result : Option (Fin n)) : val :=
  match result with
  | none => Vnullptr
  | some i => ptrValue byte b (start + i.val)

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

end LeanC.LibcBuffer
