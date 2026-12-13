import LeanC.CallStore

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
  CFunctionType (CVarScope.cons CInt64Type .nil) false CInt64Type,
  CFunctionType (Heap.WriteThrough.params element) false element.type,
  CFunctionType (ScalarDecl.parameters [element,element]) false (ScalarDecl.floating .binary32).type]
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

/-- Choose the pointer instead of the offset. For a singleton, the
first arm would move before the allocation. It needs a proof only
on the inputs with at least two elements. -/
abbrev choice :=
  let positive := Heap.Pointer.Computes.add
    (Heap.Pointer.Computes.var (d := element) ptr (start := fun _ => 0)
      (count := fun i : {n : Input // n.val - 1 ≠ 0} => i.val.val.toNat) (fun _ => Nat.zero_le _))
    ((Control.Computes.integer before).atInputs Subtype.val) (fun i => by
      have := i.val.property
      have := i.property
      omega)
  let singleton := Heap.Pointer.Computes.add
    (Heap.Pointer.Computes.var (d := element) ptr (start := fun _ => 0)
      (count := fun i : {n : Input // n.val - 1 = 0} => i.val.val.toNat) (fun _ => Nat.zero_le _))
    ((Control.Computes.integer zero).atInputs Subtype.val) (fun _ => by omega)
  Heap.Pointer.Computes.tern (count := fun n => n.val.toNat) (start := fun _ => 0)
    (Control.Computes.integer previous) positive singleton

def chooseAt := choice.pointer

theorem choiceComputes : Heap.Pointer.Computes chooseAt bindings
    (fun n => n.val.toNat) (fun _ => 0) (fun n => (index n).val) (fun _ => 1) := by
  intro n
  have run := choice n
  by_cases one : n.val - 1 = 0
  · have eq : (n.val-2).toNat = 0 := by omega
    simpa [one,eq,index,chooseAt,Heap.Pointer.Computes.pointer] using run
  · simpa [one,index,chooseAt,Heap.Pointer.Computes.pointer] using run

theorem read_source (n : Input) :
    Heap.Pointer.EvalIn (bindings n) n.val.toNat 0 readAt (index n).val 1 :=
  (Heap.Pointer.eval_choice rfl).mp (choiceComputes n)

theorem too_low (n : Input) (t : Nat) :
    ¬ ∃ j, Heap.Pointer.EvalIn (bindings n) n.val.toNat 0 (base.add (.integer minusOne.term)) j t := by
  intro bad
  obtain ⟨_,x,arg,lo,_⟩ := Heap.Pointer.add_domain.mp bad
  have eq : x = -1 := (arg.unique (.checked minusOne n)).1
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

theorem chosenSlot (n : Input) : chooseAt.atRoot (bindings n) = fun P => P ptr := by
  funext P
  have test := Control.EvalIn.checked previous n
  by_cases h : n.val - 1 = 0 <;>
    simp [chooseAt,Heap.Pointer.Computes.pointer,Heap.Pointer.atRoot,test.takes_iff,h]

theorem choiceReady : Heap.Pointer.PreparedRead limits chooseAt bindings (fun _ => 0) stored := by
  apply chooseAt.prepareReadConstant
  · simp only [stored,Int.toNat_natCast]
    exact choiceComputes.define handle (fun i => by rw [chosenSlot]; rfl)
  · exact fun i => (storeReady.written i).1

theorem choice_refused :
    ¬ Heap.Pointer.PreparedRead (limits.requiring (fun work _ => ∀ n, work.val n ≤ 7))
      chooseAt bindings (fun _ => 0) stored := by
  intro h
  exact (by decide : ¬ 8 ≤ 7) (h.resources.accepted.2 0)

/-- A singleton skips the bad displacement. Reversing the arms
would evaluate it and cannot produce a defined pointer. -/
theorem reversed_undefined (t j : Nat) :
    let one : Input := ⟨1,by decide⟩
    ¬ Heap.Pointer.EvalIn (bindings one) 1 0
      (.tern (.integer previous.term) (base.add (.integer zero.term))
        (base.add (.integer before.term))) j t := by
  intro one bad
  have guard := Control.EvalIn.checked previous one
  cases bad with
  | yes test nz _ => exact nz (test.unique guard).1
  | no _ arm =>
    obtain ⟨_,x,arg,lo,_⟩ := Heap.Pointer.add_domain.mp ⟨_,arm⟩
    have eq : x = -1 := (arg.unique (.checked before one)).1
    omega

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

namespace TwoSlots
/-- Both pointer slots are declared. Only the selected one needs
an initialized cell. The two inputs have different live extents. -/
abbrev scope := [CInt64Type, CPointerType element.type, CPointerType element.type]
def left : CVarRef (ScopedDraft scope) (CPointerType element.type) := ⟨1,rfl⟩
def right : CVarRef (ScopedDraft scope) (CPointerType element.type) := ⟨2,rfl⟩
def env (flag : Bool) : IntegerBindings := fun i =>
  if i = 0 then some (.s64,if flag then 1 else 0) else none
def test : CheckedInteger (ScopedDraft scope) env (.fixed .s64) (fun b => if b then 1 else 0) :=
  .temp _ ⟨0,rfl⟩ (fun _ => rfl) (fun b => by cases b <;> decide)
def selected := Heap.Pointer.tern (.integer test.term)
  (.var (d := element) left) (.var right)
def cell (flag : Bool) := stored (if flag then two else ⟨1,by decide⟩)

theorem root (flag : Bool) :
    selected.atRoot (env flag) = fun P => P (if flag then left else right) := by
  funext P
  have h := Control.EvalIn.checked test flag
  cases flag <;> simp [selected,Heap.Pointer.atRoot,h.takes_iff]

theorem ready :
    Heap.Pointer.PreparedRead (((ScopedDraft.empty scope).requiring (.time TimeComplexity_O1)).requiring
      (.memory MemoryComplexity_O1)) selected env (fun _ => 0) cell := by
  apply selected.prepareReadConstant
  · refine selected.defineAt (fun i => (cell i).ref) ?_ ?_
    · intro flag
      have h := Control.EvalIn.checked test flag
      cases flag
      · exact ⟨_,.no h (.var (Nat.zero_le _))⟩
      · exact ⟨_,.yes h (by decide) (.var (Nat.zero_le _))⟩
    · intro flag
      rw [root]
      cases flag <;> rfl
  · exact fun flag => (storeReady.written (if flag then two else ⟨1,by decide⟩)).1

/-- The left slot may hold a one-past pointer when the conditional
reads through the right slot. Selecting the left slot forces its base. -/
def leftBase := Heap.Pointer.var (d := element) left

theorem leftDefined (pos : Bool → Nat) (bounds : ∀ b, pos b ≤ (cell b).count.toNat) :
    Heap.Pointer.Defined leftBase env (fun b => (cell b).ref) pos pos :=
  leftBase.defineAt _ (fun b => ⟨_,.var (bounds b)⟩)

theorem agree_iff (flag : Bool) (pos : Bool → Nat) :
    selected.RootsAgree env (fun b => (cell b).ref) (fun _ => 0)
      leftBase (fun b => (cell b).ref) pos flag ↔ (flag = true → pos flag = 0) := by
  unfold Heap.Pointer.RootsAgree
  rw [root]
  cases flag
  · exact iff_of_true (fun eq => False.elim ((by decide : (2 : Nat) ≠ 1) eq)) (by simp)
  · exact ⟨fun h _ => (h rfl).2.symm,fun h _ => ⟨rfl,(h rfl).symm⟩⟩


end TwoSlots

end Examples.NativeOffset
