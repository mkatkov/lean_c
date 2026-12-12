import LeanC.PointerConstruction

/-!
Form the one-past pointer, step back to store a converted U16 and
read the same element from the base. All proofs use source declarations.
-/
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native

namespace Examples.NativeHeap

abbrev Input := { x : Int // 0 < x ∧ x ≤ 9223372036854775807 }
abbrev element := ScalarDecl.integer (.fixed .u16)
abbrev slots := [CInt64Type, CPointerType CUInt16Type,
  CFunctionType (CVarScope.cons CInt64Type .nil) false CInt64Type,
  CFunctionType (CVarScope.cons CInt64Type .nil) false CInt64Type]
def bindings (n : Input) : IntegerBindings := fun i => if i = 0 then some (.s64,n.val) else none

def count : CheckedInteger (ScopedDraft slots) bindings (.fixed .s64) Subtype.val :=
  .temp _ ⟨0,rfl⟩ (fun _ => rfl) (fun n => by
    change -9223372036854775808 ≤ n.val ∧ n.val < 9223372036854775808
    omega)

def ptr : CVarRef (ScopedDraft slots) (CPointerType element.type) := ⟨1,rfl⟩
def size (n : Input) := Heap.offset element n.val.toNat

theorem size_eq (n : Input) : size n = n.val.toNat * 2 := rfl

theorem prepared (n : Input) : Nonempty (CPreparedAllocation Heap.scalarTarget ⟨element,n.val⟩) :=
  ⟨⟨Heap.scalarLayout element, rfl, n.property.1, by
    change n.val.toNat * 2 ≤ 18446744073709551615
    omega⟩⟩

end Examples.NativeHeap

namespace Examples.NativeOffset
open Examples.NativeHeap
def difference (c : Int) (small : 1 ≤ c ∧ c ≤ 2) :
    CheckedInteger (ScopedDraft slots) bindings (.fixed .s64) (fun n => n.val - c) := by
  have fits : InRange .s64 c := by
    change -9223372036854775808 ≤ c ∧ c < 9223372036854775808
    omega
  refine ⟨.ring .differenceOp .s64 rfl count.term (.literal .s64 c fits), fun n => ?_⟩
  apply IntegerTerm.Evaluates.ring .differenceOp rfl (count.evaluates n) (.literal .s64 c fits)
  have range : InRange .s64 n.val := (count.evaluates n).range
  rw [ringAt, convert_preserves range, convert_preserves fits]
  apply checkInt_some.mpr
  exact ⟨rfl, by
    change -9223372036854775808 ≤ n.val - c ∧ n.val - c < 9223372036854775808
    omega⟩

def previous := difference 1 (by decide)
def before := difference 2 (by decide)
def minusOne : CheckedInteger (ScopedDraft slots) bindings (.fixed .s64) (fun _ => -1) :=
  .literal .s64 (-1)
def minusTwo : CheckedInteger (ScopedDraft slots) bindings (.fixed .s64) (fun _ => -2) :=
  .literal .s64 (-2)
def zero : CheckedInteger (ScopedDraft slots) bindings (.fixed .s64) (fun _ => 0) :=
  .literal .s64 0

def base := Heap.Pointer.var (d := element) ptr
def past := base.add (.integer count.term)
def back := Control.tern (.integer previous.term) (.integer minusTwo.term) (.integer minusOne.term) rfl
def forward := Control.tern (.integer previous.term) (.integer before.term) (.integer zero.term) rfl

/-- Write from the one-past pointer. Read from the base. For a singleton
the selected element is the first, otherwise it is the penultimate. -/
def writeAt := past.add back
def readAt := base.add forward
def index (n : Input) : Fin n.val.toNat := ⟨(n.val-2).toNat, by omega⟩

theorem past_source (n : Input) :
    Heap.Pointer.EvalIn (bindings n) n.val.toNat 0 past n.val.toNat 0 :=
  .add (.var (Nat.zero_le _)) (.checked count n) (by omega) (Nat.le_refl _)

theorem write_source (n : Input) :
    Heap.Pointer.EvalIn (bindings n) n.val.toNat 0 writeAt (index n).val 1 := by
  have test := Control.EvalIn.checked previous n
  simp only [index]
  by_cases h : n.val - 1 = 0
  · rw [h] at test
    exact .add (past_source n) (.no test (.checked minusOne n)) (by omega) (by omega)
  · have pos : 2 ≤ n.val := by omega
    exact .add (past_source n) (.yes test h (.checked minusTwo n)) (by omega) (by omega)

theorem read_source (n : Input) :
    Heap.Pointer.EvalIn (bindings n) n.val.toNat 0 readAt (index n).val 1 := by
  have test := Control.EvalIn.checked previous n
  simp only [index]
  by_cases h : n.val - 1 = 0
  · rw [h] at test
    exact .add (.var (Nat.zero_le _)) (.no test (.checked zero n)) (by omega) (by omega)
  · have pos : 2 ≤ n.val := by omega
    exact .add (.var (Nat.zero_le _)) (.yes test h (.checked before n)) (by omega) (by omega)

private def integerResult {sz sg} {a : CExpr (ScopedDraft slots) (CIntType sz sg)}
    (p : Control a) (n : Input) (x : Int) : Prop :=
  match sz, sg, a, p with
  | _, _, _, @Control.integer _ _ kind t => intMeaning (bindings n) t.tree = some x
  | _, _, _, _ => True

private theorem result_eq {sz sg} {a : CExpr (ScopedDraft slots) (CIntType sz sg)}
    {p : Control a} {n : Input} {x : Int} {t : Nat} (run : Control.EvalIn (bindings n) p x t) :
    integerResult p n x := by
  cases run with
  | integer h => exact h.correct
  | _ => trivial

theorem too_low (n : Input) (t : Nat) :
    ¬ ∃ j, Heap.Pointer.EvalIn (bindings n) n.val.toNat 0 (base.add (.integer minusOne.term)) j t := by
  intro bad
  obtain ⟨_,x,arg,lo,_⟩ := Heap.Pointer.add_domain.mp bad
  have result : intMeaning (bindings n) minusOne.term.tree = some x := result_eq arg
  have eq : x = -1 := Option.some.inj (result.symm.trans (minusOne.evaluates n).correct)
  omega

instance : Nonempty Input := ⟨⟨1,by decide⟩⟩

def allocation (n : Input) :=
  (CHeap.empty Heap.scalarTarget).allocate .fresh ⟨element,n.val⟩ (fun _ _ => true)

def handle (n : Input) : CDynamicMemoryBlock (allocation n).1 ⟨element,n.val⟩ :=
  (allocation n).2.block?.get (by
    obtain ⟨p⟩ := prepared n
    obtain ⟨_,granted⟩ := (allocation n).2.exists_of_grant p rfl
    rw [granted]
    rfl)

abbrev limits := ((ScopedDraft.empty slots).requiring (.time TimeComplexity_O1)).requiring
    (.memory MemoryComplexity_O1)

theorem pastReady :
    Heap.Pointer.Prepared limits past bindings handle (fun _ => 0) (fun n => n.val.toNat) :=
  (past.defineAt handle (fun i => ⟨_,past_source i⟩)).prepareConstant

abbrev unknown (_ : Input) : Heap.Contents := fun _ _ => none

theorem storeReady :
    Heap.Pointer.PreparedStore limits writeAt handle (fun _ => 0) index unknown count :=
  Heap.Pointer.prepareStoreConstant (writeAt.defineAt handle (fun i => ⟨_,write_source i⟩))
    (fun i => Heap.ValidContents.empty _) count

def stored (i : Input) : Heap.Input element :=
  ⟨(allocation i).1,i.val,handle i,
    Heap.write (unknown i) (handle i) (index i) (convertInt .u16 i.val),
    (index i).val,convertInt .u16 i.val,(storeReady.written i).2,convert_range _ _⟩

theorem readReady : Heap.Pointer.PreparedRead limits readAt bindings (fun _ => 0) stored := by
  apply readAt.prepareReadConstant
  · apply readAt.defineAt
    intro i
    simp only [stored,Int.toNat_natCast]
    exact ⟨_,read_source i⟩
  · exact fun i => (storeReady.written i).1

def two : Input := ⟨2,by decide⟩

/-- An in-range read alone cannot justify all the claims about a heap.
The second element here cannot be represented in a U16. -/
def invalidOther : Heap.Contents :=
  Heap.write (stored two).contents (handle two) ⟨1,by decide⟩ 65536

theorem invalidOther_rejected :
    Heap.read? invalidOther (handle two) 0 = some 2 ∧
      ¬ Heap.ValidContents (allocation two).1 invalidOther := by
  constructor
  · apply Heap.read_some.mpr
    exact ⟨⟨0,by decide⟩,rfl,rfl⟩
  · intro valid
    have bad : InRange .u16 65536 :=
      valid (handle two) ⟨1,by decide⟩ (show invalidOther _ 1 = some 65536 from rfl)
    exact (by decide : ¬ InRange .u16 65536) bad

end Examples.NativeOffset
