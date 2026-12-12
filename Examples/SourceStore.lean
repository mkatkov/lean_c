import LeanC.ScalarStore
import LeanC.OperationSequence
import Examples.SourceFields

namespace Examples.MemberStore
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native.Aggregate
open Examples.NativeComposite Examples.NativeUpdates

/-- The byte preceding the packed fields in the existing nested record. -/
def member : CExpr (ScopedDraft slots) CUInt8Type :=
  let container : Container := (CStructType.cons Record (.cons Alternatives .nil)).named 6
  let union : Alternatives := .mk (.cons Record (.cons CUInt64Type .nil))
  let nested := union.field (container.field (.var base) 1 (α := Alternatives)) 0 (α := Record)
  let recd : Record :=
    (CStructType.cons CUInt8Type (.cons (CBitfield CUInt16Type 0 true) (.cons Packed .nil))).named 4
  recd.field nested 0

theorem selects : LocalSelection base member [1,0,0] := by
  letI : HasStructField Container 1 Alternatives := ⟨rfl⟩
  letI : HasStructField Alternatives 0 Record := ⟨rfl⟩
  letI : HasStructField Record 0 CUInt8Type := ⟨rfl⟩
  exact .field (.field (.field .here 1 Alternatives) 0 Record) 0 CUInt8Type

theorem selected : FieldAccess base member [1,0,0] false 6 false table (.plainRead (.scalarInt .u8)) :=
  accessField false 6 false table selects
    ⟨⟨⟨rfl,_,rfl,rfl,rfl,rfl⟩,_,rfl,rfl,rfl,rfl⟩,_,rfl,rfl,rfl,rfl⟩ _

theorem offset :
    FieldLayout.locate (FieldLayout.table (declarations false 6 table)) (root false 6 false table)
      member = some (8,0) := by decide

def narrow := (rhs.scalar .x86_64).intCast .u8

theorem ready : selected.PreparedStore limits narrow := selected.prepareStoreConstant narrow

theorem result (i : Input) : selected.observe (convertInt .u8 i.2.val) =
    some (convertInt .u8 i.2.val) := by
  have h := ready.readback i
  change selected.observe (convertInt .u8 (convertInt .u8 i.2.val)) =
    some (convertInt .u8 (convertInt .u8 i.2.val)) at h
  rwa [convert_preserves (convert_range .u8 i.2.val)] at h

abbrev Pair (ctx : ScopedDraft slots) :=
  CExpr.SequenceProof ctx member (storeRhs narrow.term.expr) member none

theorem both : Pair limits :=
  ready.resources.seqConstant (CExpr.constantResources selected.constant)

abbrev budget (k : Nat) := (ScopedDraft.empty slots).requiring (fun t _ => ∀ n, t.val n ≤ k)

/-- Each operation fits seven units individually. The sequence also
repeats the three field selections and root lookup. -/
theorem separate :
    selected.PreparedStore (budget 7) narrow ∧ CExpr.ResourceProof (budget 7) member :=
  ⟨selected.prepareStore (budget 7) narrow (.derive ⟨trivial,fun _ => Nat.le_refl 7⟩),
    .derive ⟨trivial,fun _ => (show 4 ≤ 7 by decide)⟩⟩

theorem pair_fits_iff (k : Nat) : Pair (budget k) ↔ 11 ≤ k := by
  constructor
  · intro h
    exact h.accepted.2 0
  · intro h
    have store : CExpr.ResourceProof (budget k) member (storeRhs narrow.term.expr) :=
      .derive ⟨trivial,fun _ => Nat.le_trans (show 7 ≤ 11 by decide) h⟩
    have read : CExpr.ResourceProof (budget k) member :=
      .derive ⟨trivial,fun _ => Nat.le_trans (show 4 ≤ 11 by decide) h⟩
    exact store.seq read ⟨trivial,fun _ => h⟩

theorem rejected : ¬ Pair (budget 7) := fun h => (by decide : ¬ 11 ≤ 7) ((pair_fits_iff 7).mp h)

end Examples.MemberStore

namespace Examples.FloatStore
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.FloatModel LeanC.Native

abbrev Input := {x : Int // InRange .s64 x}
instance : Nonempty Input := ⟨⟨0,by decide⟩⟩
abbrev element := ScalarDecl.floating .binary32
abbrev slots := [CInt64Type, CPointerType element.type]
abbrev limits := ((ScopedDraft.empty slots).requiring (.time TimeComplexity_O1)).requiring
    (.memory MemoryComplexity_O1)

def bindings (i : Input) : IntegerBindings := fun j => if j = 0 then some (.s64,i.val) else none

def input : CheckedInteger (ScopedDraft slots) bindings (.fixed .s64) Subtype.val :=
  .temp _ ⟨0,rfl⟩ (fun _ => rfl) (fun i => i.property)

def zero : CheckedInteger (ScopedDraft slots) bindings (.fixed .s64) (fun _ => 0) := .literal .s64 0
def one : CheckedInteger (ScopedDraft slots) bindings (.fixed .s64) (fun _ => 1) := .literal .s64 1

def ptr : CVarRef (ScopedDraft slots) (CPointerType element.type) := ⟨1,rfl⟩
def index (i : Input) : Fin 2 := if i.val = 0 then 0 else 1
def selectCell := Control.tern (.integer input.term) (.integer one.term) (.integer zero.term) rfl
def path := (Heap.Pointer.var (d := element) ptr).add selectCell

theorem atIndex (i : Input) : Heap.Pointer.EvalIn (bindings i) 2 0 path (index i).val 1 := by
  have test := Control.EvalIn.checked input i
  unfold index
  split
  · rename_i h
    change Control.EvalIn _ _ i.val _ at test
    rw [h] at test
    exact .add (.var (Nat.zero_le _)) (.no test (.checked zero i)) rfl (by decide)
  · rename_i h
    exact .add (.var (Nat.zero_le _)) (.yes test h (.checked one i)) rfl (by decide)

def allocation := (CHeap.empty Heap.scalarTarget).allocate .fresh ⟨element,2⟩ (fun _ _ => true)
def handle (_ : Input) : CDynamicMemoryBlock allocation.1 ⟨element,2⟩ :=
  allocation.2.block?.get (by
    obtain ⟨_,ok⟩ := allocation.2.exists_of_grant
      ⟨Heap.scalarLayout element,rfl,by decide,by decide⟩ rfl
    rw [ok]; rfl)

def unknown (_ : Input) : Heap.Contents := fun _ _ => none
def rounded := (input.scalar .x86_64).toFloat .binary32
def representation (i : Input) := element.stored (integerObservation .binary32 i.val)

theorem ready : Heap.Pointer.PreparedScalarStore limits path handle (fun _ => 0) index unknown rounded :=
  Heap.Pointer.prepareScalarStoreConstant (path.defineAt handle (fun i => ⟨_,atIndex i⟩))
    (fun _ => Heap.ValidContents.empty _) rounded

theorem readback (i : Input) :
    Heap.read? (ready.updated i).contents (handle i) (index i).val = some (representation i) :=
  (ready.written i).2

theorem rounded_tie : representation ⟨16777217,by decide⟩ = 0x4b800000 := by decide

theorem both : ready.resources.ThenRead :=
  ready.resources.seqConstant (CExpr.constantResources (fun n =>
    ⟨congrArg Nat.succ (path.constant n).1,(path.constant n).2⟩))

end Examples.FloatStore
