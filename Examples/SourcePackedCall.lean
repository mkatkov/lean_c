import Examples.SourceCallStore
import LeanC.PackedCall
import Examples.SourceCall

namespace Examples.PackedCall
open LeanC LeanC.Clight LeanC.Clight.ObjectModel LeanC.Native LeanC.Native.Aggregate LeanC.Native.IntegerCall
open Examples.NativeComposite Examples.NativeUpdates Examples.NativeResources.Field Examples.MemberCall

/-- A five-bit field in a nested struct inside a union. The old carrier
and the argument are independent inputs. -/
abbrev carrierBefore (i : Input) := raw i.1
abbrev answer (i : Input) := (-low i) % 32

theorem update : selectedField.PreparedCallUpdate limits carrierBefore (.integer rhs.term)
    bindings (fun i => i.2.val) negateRef negate :=
  selectedField.prepareCallUpdateConstant carrierBefore (fun i => initialized i.1) call

theorem checked : update.resources.ThenRead :=
  update.resources.seqConstant (CExpr.constantResources selectedField.constant)

theorem plain : writeReady.resources.ThenRead :=
  writeReady.resources.seqConstant (CExpr.constantResources selectedField.constant)

theorem answer_eq (i : Input) : windowValue false 5 (-low i) = answer i := by
  change (-low i - 0).fmod 32 + 0 = _
  rw [Int.sub_zero, Int.fmod_eq_emod_of_nonneg _ (by decide), Int.add_zero]

theorem result (i : Input) :
    selectedField.observe (selectedField.updated carrierBefore (fun i => -low i) i) =
      some (answer i) := by
  rw [← answer_eq]
  exact (update.reload checked.second).read i

abbrev budget (work cells : Nat) :=
  (ScopedDraft.empty slots).requiring (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ cells)

abbrev Fits (work cells : Nat) :=
  ∃ h : selectedField.PreparedCallUpdate (budget work cells) carrierBefore (.integer rhs.term)
      bindings (fun i => i.2.val) negateRef negate, h.resources.ThenRead

/-- The threshold follows from both actual expression trees. The single
parameter cell is available again once the call has returned. -/
theorem fits_iff (work cells : Nat) : Fits work cells ↔ 16 ≤ work ∧ 1 ≤ cells := by
  constructor
  · rintro ⟨_,both⟩
    exact both.accepted.2 0
  · rintro ⟨w,c⟩
    have arg : Control.Prepared (budget work cells) (.integer rhs.term) bindings
        (fun i => i.2.val) :=
      ⟨.derive ⟨trivial,fun _ => ⟨Nat.le_trans (Nat.le_of_ble_eq_true rfl) w,Nat.zero_le _⟩⟩,
        call.arg.domain,call.arg.defined⟩
    have invoked := IntegerCall.prepare arg negateRef negate
      (.derive ⟨trivial,fun _ => ⟨Nat.le_trans (Nat.le_of_ble_eq_true rfl) w,c⟩⟩)
    have stored := selectedField.prepareCallUpdate carrierBefore update.initialized invoked
      (.derive ⟨trivial,fun _ => ⟨Nat.le_trans (Nat.le_of_ble_eq_true rfl) w,c⟩⟩)
    exact ⟨stored,stored.resources.seq
      (.derive ⟨trivial,fun _ => ⟨Nat.le_trans (Nat.le_of_ble_eq_true rfl) w,Nat.zero_le _⟩⟩)
      ⟨trivial,fun _ => ⟨w,c⟩⟩⟩

end Examples.PackedCall

namespace Examples.PackedCall.Overlap
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.ObjectModel
open LeanC.Native LeanC.Native.Aggregate LeanC.Native.IntegerCall
open Examples.NativeUpdates (Input bindings)
open Examples.MemberCall (low negate)
open Examples.NativeResources.Field (initialized)
open Examples.CopyIndex (countLaw counts leafCounts)

/-- Two views of the same 16-bit unit. Reuse the five-bit unsigned
declaration and the checked unary callee from the nested example. -/
abbrev Small := CBitfield CInt16Type 3
abbrev Whole := CBitfield CUInt16Type 16
abbrev Members := [Examples.NativeComposite.Packed, Small, Examples.SignedSlice.Record, Whole]
abbrev Choice := CUnionType Members (some 9)
abbrev views := (inferInstance : MemberEncodings Members)
abbrev slots := [Choice, CUInt64Type, CFunctionType (params .u8) false CInt32Type,
  CFunctionType (params .u64) false CUInt64Type]
def base : CVarRef (ScopedDraft slots) Choice := ⟨0,rfl⟩
def ref : Callee slots .u8 .s32 := ⟨2,rfl⟩

def wide : CExpr (ScopedDraft slots) CInt16Type :=
  CExpr.bitfield (.var base) 0 (α := CUInt16Type) (n := 5) (valid := by decide) rfl

def narrow : CExpr (ScopedDraft slots) CInt16Type :=
  CExpr.bitfield (.var base) 1 (α := CInt16Type) (n := 3) (valid := by decide) rfl

theorem dst : FieldAccess base wide [0] true 9 false views (.sliceRead .u16 5) := by
  letI : HasStructField Choice 0 Examples.NativeComposite.Packed := ⟨rfl⟩
  letI : CFieldResult Examples.NativeComposite.Packed CInt16Type :=
    .bitfield (inferInstance : CBitfieldCarrier CUInt16Type) 5 (by decide)
  exact accessField (base := base) (source := wide) true 9 false views (.field .here 0 Examples.NativeComposite.Packed)
    ⟨rfl,_,rfl,rfl,rfl,rfl⟩ _

theorem src : FieldAccess base narrow [1] true 9 false views (.sliceRead .s16 3) := by
  letI : HasStructField Choice 1 Small := ⟨rfl⟩
  letI : CFieldResult Small CInt16Type :=
    .bitfield (inferInstance : CBitfieldCarrier CInt16Type) 3 (by decide)
  exact accessField (base := base) (source := narrow) true 9 false views (.field .here 1 Small) ⟨rfl,_,rfl,rfl,rfl,rfl⟩ _

theorem shared : dst.SameCarrier src := dst.sameCarrier src

def arg : CheckedInteger (ScopedDraft slots) bindings (.fixed .u64) (fun i => i.2.val) :=
  .temp _ ⟨1,rfl⟩ (fun _ => rfl) (fun i => i.2.property)

theorem call : Prepared (CExpr.constantLimits slots) (.integer arg.term) bindings
    (fun i => i.2.val) ref negate :=
  prepareConstant _ (fun i => ⟨_,Control.EvalIn.checked arg i⟩) ref negate

def identityRef : Callee slots .u64 .u64 := ⟨3,rfl⟩

def identity : Body .u64 .u64 (fun i : Input => i.2.val) (fun i => i.2.val) :=
  .temp _ ⟨0,rfl⟩ (fun i => by
    change some (IntKind.u64,convertInt .u64 i.2.val) = some (IntKind.u64,i.2.val)
    rw [convert_preserves (show InRange .u64 i.2.val from i.2.property)])
    (fun i => i.2.property)

theorem secondCall : Prepared (CExpr.constantLimits slots) (.integer arg.term) bindings
    (fun i => i.2.val) identityRef identity :=
  prepareConstant _ (fun i => ⟨_,Control.EvalIn.checked arg i⟩) identityRef identity

def prices := counts fun slots site =>
  if site.slot = ref.toNat then call.implementation.price call.implementation_exact.1 0 leafCounts
  else if site.slot = identityRef.toNat then
    secondCall.implementation.price secondCall.implementation_exact.1 0 leafCounts
  else leafCounts.invoke slots site

abbrev limited (time cells cap : Nat) :=
  ((ScopedDraft.empty slots).requiring
    (fun t m => ∀ n, t.val n ≤ time ∧ m.val n ≤ cells)).limiting prices countLaw ⟨cap⟩

theorem store : dst.PreparedCallUpdate (limited 14 1 4) carrierBefore (.integer arg.term)
    bindings (fun i => i.2.val) ref negate :=
  dst.prepareCallUpdate carrierBefore (fun i => initialized i.1)
    (IntegerCall.prepare (Control.prepare _ _ call.arg.defined) ref negate)

abbrev Pair (ctx : ScopedDraft slots) :=
  CExpr.SequenceProof ctx wide (storeRhs (invoke ref arg.term.expr negate))
    narrow (storeRhs arg.term.expr)

theorem both : Pair (limited 14 1 4) := store.resources.seq sourceResources

theorem reading : CExpr.SequenceProof (limited 14 1 4) wide (storeRhs (invoke ref arg.term.expr negate))
    narrow none := store.resources.seq sourceResources

def intermediate := dst.updated carrierBefore (fun i => -low i)
def final := src.updated intermediate (fun i => i.2.val)
def observed (i : Input) := src.result (intermediate i)
    (shared.updated_range (fun i => -low i) store.initialized i)

theorem readReady : src.PreparedRead (limited 14 1 4) intermediate observed :=
  shared.read _ store.call.arg.domain store.initialized reading.second

theorem second : src.PreparedUpdate (limited 14 1 4) intermediate arg :=
  shared.write _ store.call.arg.domain store.initialized arg both.second

/-- A later load must see the negative signed value. A later
assignment must preserve the two high bits of the previous write. -/
theorem stale :
    let i : Input := (0,⟨1,by decide⟩)
    intermediate i = 31 ∧ observed i = -1 ∧ src.observe (carrierBefore i) = some 0 ∧
    final i = 25 ∧ src.updated carrierBefore (fun i => i.2.val) i = 1 := by
  decide +kernel

private theorem larger {α : Type} [IsCType α] {a : CExpr (ScopedDraft slots) α}
    {write : Option (StoreRhs slots)} {work cells cap : Nat}
    (t : 14 ≤ work) (m : 1 ≤ cells) (e : 4 ≤ cap)
    (old : CExpr.ResourceProof (limited 14 1 4) a write) :
    CExpr.ResourceProof (limited work cells cap) a write := by
  apply CExpr.ResourceProof.derive
  · exact ⟨trivial,fun i => ⟨Nat.le_trans (old.accepted.2 i).1 t,Nat.le_trans (old.accepted.2 i).2 m⟩⟩
  exact ⟨trivial,Nat.le_trans old.additional.2 e⟩

theorem limits (work cells cap : Nat) :
    (dst.PreparedCallUpdate (limited work cells cap) carrierBefore (.integer arg.term)
        bindings (fun i => i.2.val) ref negate ∧ Pair (limited work cells cap)) ↔
      14 ≤ work ∧ 1 ≤ cells ∧ 4 ≤ cap := by
  constructor
  · rintro ⟨_,pair⟩
    exact ⟨(pair.accepted.2 0).1,(pair.accepted.2 0).2,pair.additional.2⟩
  rintro ⟨t,m,e⟩
  have input : Control.Prepared (limited work cells cap) (.integer arg.term) bindings
      (fun i => i.2.val) :=
    ⟨larger t m e store.call.arg.resources,call.arg.domain,call.arg.defined⟩
  have charged := larger t m e both.first
  exact ⟨dst.prepareCallUpdate carrierBefore store.initialized
      (IntegerCall.prepare input ref negate (larger t m e store.call.resources)) charged,
    charged.seq (larger t m e both.second) ⟨trivial,fun _ => ⟨t,m⟩⟩ ⟨trivial,e⟩⟩

/-- The individual operations each fit. Their combination is refused. -/
theorem separate :
    let c := limited 14 1 3
    CExpr.ResourceProof c wide (storeRhs (invoke ref arg.term.expr negate)) ∧
    CExpr.ResourceProof c narrow (storeRhs arg.term.expr) ∧ ¬ Pair c := by
  refine ⟨sourceResources,sourceResources,?_⟩
  intro pair
  exact (by decide : ¬ 4 ≤ 3) pair.additional.2

abbrev calls := limited 18 1 6

theorem firstStore : dst.PreparedCallUpdate calls carrierBefore (.integer arg.term)
    bindings (fun i => i.2.val) ref negate :=
  dst.prepareCallUpdate carrierBefore store.initialized
    (IntegerCall.prepare (Control.prepare _ _ call.arg.defined) ref negate)

theorem later : Prepared calls (.integer arg.term) bindings
    (fun i => i.2.val) identityRef identity :=
  IntegerCall.prepare firstStore.call.arg identityRef identity

theorem throughCall : firstStore.ThenCall src later :=
  firstStore.thenCall src later (firstStore.resources.seq sourceResources)

theorem throughCosts (n : Nat) :
    throughCall.resources.time.val n = 18 ∧ throughCall.resources.cells.val n = 1 ∧
    (throughCall.resources.charges prices).val = 6 :=
  ⟨rfl,rfl,rfl⟩

theorem required {time cells cap : Nat}
    (permit : CExpr.SequenceProof (limited time cells cap)
      wide (storeRhs (invoke ref arg.term.expr negate))
      narrow (storeRhs (invoke identityRef arg.term.expr identity))) :
    18 ≤ time ∧ 1 ≤ cells ∧ 6 ≤ cap :=
  ⟨(permit.accepted.2 0).1,(permit.accepted.2 0).2,permit.additional.2⟩

theorem startTwice : dst.PreparedCallUpdate (limited 20 1 6) carrierBefore (.integer arg.term)
    bindings (fun i => i.2.val) ref negate :=
  dst.prepareCallUpdate carrierBefore store.initialized
    (IntegerCall.prepare (Control.prepare _ _ call.arg.defined) ref negate)

/-- Reuse one definition. Each use still pays for its body. -/
theorem twice : startTwice.ThenCall src startTwice.call :=
  startTwice.thenCall src startTwice.call (startTwice.resources.seq sourceResources)

namespace Consume
open Examples.MemberCall (negateOn)

abbrev context := limited 18 1 5

theorem before : dst.PreparedCallUpdate context carrierBefore (.integer arg.term)
    bindings (fun i => i.2.val) ref negate :=
  dst.prepareCallUpdate carrierBefore store.initialized
    (IntegerCall.prepare (Control.prepare _ _ call.arg.defined) ref negate)

theorem sameDefinition {scope : List Type} (slot : Callee scope .u8 .s32) (x y : Input → Int) :
    Compatible slot (negateOn x) slot (negateOn y) :=
  .inr ⟨rfl,rfl,rfl,rfl⟩

/-- One definition is called twice. The second argument is the actual
signed three-bit read after the first call's five-bit store. -/
theorem reused : before.ThenReadCall src ref (negateOn observed) :=
  before.thenReadCall src ref (.same shared) (negateOn observed)
    (linked := sameDefinition ref (fun i => i.2.val) observed)

def unsigned (x : Input → Int) : Body .u64 .u64 x (fun i => convertInt .u64 (x i)) :=
  .temp _ ⟨0,rfl⟩ (fun _ => rfl) (fun _ => convert_range _ _)

theorem distinct : before.ThenReadCall src identityRef (unsigned observed) :=
  before.thenReadCall src identityRef (.same shared) (unsigned observed)

abbrev converted (i : Input) := -convertInt .u8 (observed i)
def old (i : Input) := src.result (carrierBefore i) (shared.range (store.initialized i))

theorem changed :
    let i : Input := (0,⟨1,by decide⟩)
    observed i = -1 ∧ converted i = -255 ∧ -convertInt .u8 (old i) = 0 ∧
      convertInt .u64 (observed i) = 18446744073709551615 := by
  decide +kernel

theorem stale_denied :
    ¬ before.ThenReadCall src ref (negateOn old) := by
  intro ready
  have bad : old (0,⟨1,by decide⟩) = observed (0,⟨1,by decide⟩) := ready.use.observed _
  exact (by decide +kernel : old (0,⟨1,by decide⟩) ≠ observed (0,⟨1,by decide⟩)) bad

theorem underpriced (cap : Nat) :
    ¬ (contract (negateOn observed)).Accounted
      (context.limiting leafCounts countLaw ⟨cap⟩) ref.toNat := by
  intro cheap
  have bad : 1 ≤ 0 := (cheap 0).2
  omega

theorem charges (n : Nat) :
    reused.use.resources.time.val n = 18 ∧ reused.use.resources.cells.val n = 1 ∧
    (reused.use.resources.charges prices).val = 5 ∧
    distinct.use.resources.time.val n = 16 ∧ distinct.use.resources.cells.val n = 1 ∧
    (distinct.use.resources.charges prices).val = 5 :=
  ⟨rfl,rfl,rfl,rfl,rfl,rfl⟩

theorem necessary {time cells cap : Nat}
    {first : dst.PreparedCallUpdate (limited time cells cap) carrierBefore (.integer arg.term)
      bindings (fun i => i.2.val) ref negate}
    (permit : first.ThenReadCall src ref (negateOn observed)) :
    18 ≤ time ∧ 1 ≤ cells ∧ 5 ≤ cap :=
  ⟨(permit.use.resources.accepted.2 0).1,(permit.use.resources.accepted.2 0).2,
    permit.use.resources.additional.2⟩

abbrev plainCtx := limited 12 1 3

theorem direct : dst.PreparedUpdate plainCtx carrierBefore arg :=
  dst.prepareUpdate plainCtx carrierBefore store.initialized arg

def fromPlain (i : Input) := src.result _
  (shared.updated_range (fun i => i.2.val) direct.initialized i)

theorem plainRead : dst.ReadCall plainCtx carrierBefore (fun i => i.2.val)
    (storeRhs arg.term.expr) src ref (negateOn fromPlain) :=
  direct.thenReadCall src ref (.same shared) (negateOn fromPlain)

theorem constantStore : dst.PreparedCallUpdate (CExpr.constantLimits slots) carrierBefore
    (.integer arg.term) bindings (fun i => i.2.val) ref negate :=
  dst.prepareCallUpdateConstant carrierBefore store.initialized call

theorem constant : constantStore.ThenReadCall src ref (negateOn observed) :=
  constantStore.thenReadCallConstant src ref (.same shared) (negateOn observed)
    (linked := sameDefinition ref (fun i => i.2.val) observed)

theorem refused (time cells cap : Nat)
    (low : time < 18 ∨ cells < 1 ∨ cap < 5) :
    ¬ ∃ first : dst.PreparedCallUpdate (limited time cells cap) carrierBefore (.integer arg.term)
      bindings (fun i => i.2.val) ref negate, first.ThenReadCall src ref (negateOn observed) := by
  rintro ⟨_,admit⟩
  obtain ⟨work,space,extra⟩ := necessary admit
  omega

theorem unaccounted (cap : Nat) :
    ¬ dst.ReadCall (context.limiting leafCounts countLaw ⟨cap⟩) carrierBefore
      (fun i => -low i) (storeRhs (invoke ref arg.term.expr negate)) src ref (negateOn observed) :=
  fun h => underpriced cap h.accounted

end Consume

end Examples.PackedCall.Overlap

namespace Examples.PackedCall.Separate
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.ObjectModel
open LeanC.Native LeanC.Native.Aggregate LeanC.Native.IntegerCall
open Examples.NativeComposite Examples.NativeUpdates Examples.NativeResources.Field
open Examples.MemberCall
open Examples.CopyIndex (counts countLaw leafCounts)

/-- Select the same declared member in the direct record, while the
first store still targets the record inside the union. -/
def earlier : CExpr (ScopedDraft slots) CInt16Type :=
  let container : Container := (CStructType.cons Record (.cons Alternatives .nil)).named 6
  CExpr.bitfield (container.field (.var base) 0 (α := Record)) 2
    (α := CUInt16Type) (n := 5) (valid := by decide) rfl

theorem other : FieldAccess base earlier [0,2] false 6 false table (.sliceRead .u16 5) := by
  letI : HasStructField Container 0 Record := ⟨rfl⟩
  letI : HasStructField Record 2 Packed := ⟨rfl⟩
  letI : CFieldResult Packed CInt16Type := .bitfield (inferInstance : CBitfieldCarrier CUInt16Type) 5 (by decide)
  exact accessField (base := base) (source := earlier) false 6 false table
    (.field (.field .here 0 Record) 2 Packed) ⟨⟨rfl,_,rfl,rfl,rfl,rfl⟩,_,rfl,rfl,rfl,rfl⟩ _

theorem offsets : selectedField.point = (10,0) ∧ other.point = (2,0) := ⟨rfl,rfl⟩

theorem apart : selectedField.Separate other := by
  unfold FieldAccess.Separate
  rw [offsets.1,offsets.2]
  decide

def prices := counts fun slots site =>
  if site.slot = negateRef.toNat then call.implementation.price call.implementation_exact.1 0 leafCounts
  else leafCounts.invoke slots site

abbrev limited (work cells extra : Nat) := (budget work cells).limiting prices countLaw ⟨extra⟩

theorem start : selectedField.PreparedCallUpdate (limited 21 1 5) carrierBefore
    (.integer rhs.term) bindings (fun i => i.2.val) negateRef negate :=
  selectedField.prepareCallUpdate carrierBefore update.initialized
    (IntegerCall.prepare (Control.prepare _ _ call.arg.defined) negateRef negate)

variable (old : Input → Fin 65536)

abbrev prior (i : Input) := raw (old i)
abbrev changed := selectedField.updated carrierBefore (fun i => -low i)
def observed (i : Input) := other.result (prior old i) (initialized (old i))

theorem value (i : Input) : observed old i = prior old i % 32 := by
  apply Option.some.inj
  unfold observed prior
  rw [← other.result_eq _ (initialized (old i))]
  have orig := original (old i)
  rw [FieldAccess.observe,selectedField.point_eq,offsets.1] at orig
  rw [FieldAccess.observe,other.point_eq,offsets.2]
  exact orig

theorem words : selectedField.CarrierAfter other changed (prior old) :=
  .separate apart (fun i => initialized (old i))

theorem read : start.ThenReadCall other negateRef (negateOn (observed old)) (prior old) :=
  start.thenReadCall other negateRef (words old) (negateOn (observed old))
    (linked := Overlap.Consume.sameDefinition negateRef (fun i => i.2.val) (observed old))

theorem constant : update.ThenReadCall other negateRef (negateOn (observed old)) (prior old) :=
  update.thenReadCallConstant other negateRef (words old) (negateOn (observed old))
    (linked := Overlap.Consume.sameDefinition negateRef (fun i => i.2.val) (observed old))

theorem charges (n : Nat) :
    (read old).use.resources.time.val n = 21 ∧ (read old).use.resources.cells.val n = 1 ∧
      ((read old).use.resources.charges prices).val = 5 :=
  ⟨rfl,rfl,rfl⟩

theorem refused {work cells extra : Nat} (low : work < 21 ∨ cells < 1 ∨ extra < 5) :
    ¬ ∃ first : selectedField.PreparedCallUpdate (limited work cells extra) carrierBefore
        (.integer rhs.term) bindings (fun i => i.2.val) negateRef negate,
      first.ThenReadCall other negateRef (negateOn (observed old)) (prior old) := by
  rintro ⟨_,permit⟩
  have time : 21 ≤ work := (permit.use.resources.accepted.2 0).1
  have space : 1 ≤ cells := (permit.use.resources.accepted.2 0).2
  have cap : 5 ≤ extra := permit.use.resources.additional.2
  omega

/-- An initialized zero at offset two cannot be replaced by the new
five-bit result from offset ten when checking the argument. -/
theorem wrong_unit :
    ¬ start.ThenReadCall other negateRef (negateOn answer) (prior (fun _ => 0)) := by
  intro h
  have eq : answer (0,⟨1,by decide⟩) = observed (fun _ => 0) (0,⟨1,by decide⟩) := h.use.observed _
  exact (by decide +kernel : answer (0,⟨1,by decide⟩) ≠ observed (fun _ => 0) (0,⟨1,by decide⟩)) eq

theorem out_of_range :
    ¬ selectedField.CarrierAfter other changed (fun _ => 65536) := by
  intro h
  have ok := h.ranges update.initialized (0,⟨1,by decide⟩)
  exact (by decide : ¬ (65536 : Int) < 65536) ok.2

theorem beforeBoth : selectedField.PreparedCallUpdate (limited 23 1 6) carrierBefore
    (.integer rhs.term) bindings (fun i => i.2.val) negateRef negate :=
  selectedField.prepareCallUpdate carrierBefore update.initialized
    (IntegerCall.prepare (Control.prepare _ _ call.arg.defined) negateRef negate)

theorem both : beforeBoth.ThenCall other beforeBoth.call (prior old) :=
  beforeBoth.thenCall other beforeBoth.call (beforeBoth.resources.seq sourceResources)
    (prior old) (words old)

theorem bothCost (n : Nat) :
    (both old).resources.time.val n = 23 ∧ (both old).resources.cells.val n = 1 ∧
      ((both old).resources.charges prices).val = 6 :=
  ⟨rfl,rfl,rfl⟩

/-- Loading the member and assigning it directly use the same source
paths. Only the second command and its own charge differ. -/
theorem plainRead : CExpr.SequenceProof (limited 21 1 5)
    term (storeRhs (invoke negateRef rhs.term.expr negate)) earlier none :=
  start.resources.seq sourceResources

theorem plainWrite : CExpr.SequenceProof (limited 21 1 5)
    term (storeRhs (invoke negateRef rhs.term.expr negate)) earlier (storeRhs rhs.term.expr) :=
  start.resources.seq sourceResources

theorem afterDirect : selectedField.ReadCall (limited 21 1 5)
    carrierBefore (fun i => i.2.val) (storeRhs rhs.term.expr) other negateRef
    (negateOn (observed old)) (prior old) :=
  (selectedField.prepareUpdate (limited 21 1 5) carrierBefore update.initialized rhs).thenReadCall
    other negateRef (.separate apart (fun i => initialized (old i))) (negateOn (observed old))
    (current := prior old)

end Examples.PackedCall.Separate


namespace Examples.PackedCall.Overlap.Bytes
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.ObjectModel
open LeanC.Native LeanC.Native.Aggregate LeanC.Native.IntegerCall
open Examples.NativeUpdates (Input bindings)
open Examples.MemberCall (low negate negateOn)
open Examples.SignedSlice (Record Last)
open Consume (unsigned sameDefinition)

/-- The nested signed field is in byte one of the same union as the
unsigned word. Its three bits are at positions 12 through 14. -/
def partFrom {σ : List Type} (start : CExpr (ScopedDraft σ) Choice) : CExpr (ScopedDraft σ) CInt8Type :=
  let union : Choice := .ofFields (.cons Examples.NativeComposite.Packed
    (.cons Small (.cons Record (.cons Whole .nil))))
  CExpr.bitfield (union.field start 2 (α := Record)) 2
    (α := CInt8Type) (n := 3) (valid := by decide) rfl

def fullAt {σ : List Type} (obj : CVarRef (ScopedDraft σ) Choice) : CExpr (ScopedDraft σ) CUInt16Type :=
  CExpr.bitfield (.var obj) 3 (α := CUInt16Type) (n := 16) (valid := by decide) rfl

theorem partPath {σ : List Type} (start : CExpr (ScopedDraft σ) Choice) :
    SelectionFrom start (partFrom start) [2,2] := by
  letI : HasStructField Choice 2 Record := ⟨rfl⟩
  letI : HasStructField Record 2 Last := ⟨rfl⟩
  letI : CFieldResult Last CInt8Type := .bitfield (inferInstance : CBitfieldCarrier CInt8Type) 3 (by decide)
  exact .field (.field .here 2 Record) 2 Last

theorem highAt {σ : List Type} (obj : CVarRef (ScopedDraft σ) Choice) :
    FieldAccess obj (partFrom (.var obj)) [2,2] true 9 false views (.sliceRead .s8 3) :=
  accessField (base := obj) (source := partFrom (.var obj)) true 9 false views
    (partPath _) ⟨⟨rfl,_,rfl,rfl,rfl,rfl⟩,_,rfl,rfl,rfl,rfl⟩ _

theorem wholeAt {σ : List Type} (obj : CVarRef (ScopedDraft σ) Choice) :
    FieldAccess obj (fullAt obj) [3] true 9 false views (.sliceRead .u16 16) := by
  letI : HasStructField Choice 3 Whole := ⟨rfl⟩
  letI : CFieldResult Whole CUInt16Type :=
    .bitfield (inferInstance : CBitfieldCarrier CUInt16Type) 16 (by decide)
  exact accessField (base := obj) (source := fullAt obj) true 9 false views
    (.field .here 3 Whole) ⟨rfl,_,rfl,rfl,rfl,rfl⟩ _

theorem widerAt {σ : List Type} (obj : CVarRef (ScopedDraft σ) Choice) :
    (highAt obj).Overlap (wholeAt obj) := by
  constructor
  · intro h
    have eq : (1 : Int) = 0 := h.offset
    contradiction
  · unfold FieldAccess.Separate
    change ¬ ((1 : Int) + 1 ≤ 0 ∨ 0 + 2 ≤ 1)
    decide

theorem readWhole {σ : List Type} (obj : CVarRef (ScopedDraft σ) Choice) {x}
    (ok : rawRange (.sliceRead .u16 16) x) : (wholeAt obj).result _ ok = x := by
  have read := (wholeAt obj).result_eq _ ok
  rw [FieldAccess.observe,(wholeAt obj).point_eq,Option.bind_some,
    Packed.read_of_admits ((wholeAt obj).admits ok)] at read
  have eq := Option.some.inj read
  change (x.fdiv 1 - 0).fmod 65536 + 0 = (wholeAt obj).result _ ok at eq
  have range : 0 ≤ x ∧ x < 65536 := ok
  rw [Int.fdiv_eq_ediv_of_nonneg _ (by decide),Int.ediv_one,Int.sub_zero,
    Int.fmod_eq_emod_of_nonneg _ (by decide),Int.emod_eq_of_lt range.1 range.2,Int.add_zero] at eq
  exact eq.symm

def part := partFrom (.var base)
def full := fullAt base
theorem high : FieldAccess base part [2,2] true 9 false views (.sliceRead .s8 3) := highAt base
theorem whole : FieldAccess base full [3] true 9 false views (.sliceRead .u16 16) := wholeAt base

theorem offsets : high.point = (1,4) ∧ whole.point = (0,0) := ⟨rfl,rfl⟩
theorem wider : high.Overlap whole := widerAt base

theorem smaller : whole.Overlap high :=
  ⟨fun h => wider.1 ⟨h.offset.symm,h.size.symm⟩,fun apart => wider.2 apart.symm⟩

abbrev upper (i : Input) := Examples.SignedSlice.raw (Packed.byteAt (carrierBefore i) 1)

theorem put : high.PreparedCallUpdate (CExpr.constantLimits slots) upper (.integer arg.term)
    bindings (fun i => i.2.val) ref negate :=
  high.prepareCallUpdateConstant upper (fun i => Examples.SignedSlice.valid (Packed.byteAt (carrierBefore i) 1)) call

abbrev changed := high.updated upper (fun i => -low i)
def joined (i : Input) := high.merge whole (changed i) (Packed.byteAt (carrierBefore i))

theorem mixed : high.CarrierAfter whole changed joined :=
  .overlap wider (fun i => Packed.byteAt (carrierBefore i))

def wordValue (i : Input) := whole.result _ (mixed.ranges put.initialized i)

theorem readWord : put.ThenReadCall whole identityRef (unsigned wordValue) joined :=
  put.thenReadCallConstant whole identityRef mixed (unsigned wordValue)

theorem replaceAll : whole.PreparedCallUpdate (CExpr.constantLimits slots) carrierBefore
    (.integer arg.term) bindings (fun i => i.2.val) ref negate :=
  whole.prepareCallUpdateConstant carrierBefore store.initialized call

abbrev replaced := whole.updated carrierBefore (fun i => -low i)
def extracted (i : Input) := whole.merge high (replaced i) (fun _ => 0)

theorem covered : whole.CarrierAfter high replaced extracted :=
  .overlap smaller (fun _ _ => 0)

def signedValue (i : Input) := high.result _ (covered.ranges replaceAll.initialized i)

theorem readPart : replaceAll.ThenReadCall high ref (negateOn signedValue) extracted :=
  replaceAll.thenReadCallConstant high ref covered (negateOn signedValue)
    (linked := sameDefinition ref (fun i => i.2.val) signedValue)

/-- A one-byte write preserves the low byte of the two-byte read.
Conversely the full-width write supplies every bit of the later byte. -/
theorem byte_values (i : Input) :
    joined i = carrierBefore i % 256 + 256 * changed i ∧
    extracted i = replaced i / 256 := by
  have a := Packed.range (high.admits (put.initialized i)) (-low i)
  change 0 ≤ changed i ∧ changed i < 256 at a
  have b := Packed.range (whole.admits (replaceAll.initialized i)) (-low i)
  change 0 ≤ replaced i ∧ replaced i < 65536 at b
  change (↑(carrierBefore i % 256).toNat + 256 * (↑(changed i % 256).toNat + 256 * 0) : Int) = _ ∧
    (↑(replaced i / 256 % 256).toNat + 256 * 0 : Int) = _
  omega

theorem word_value (i : Input) : wordValue i = joined i :=
  readWhole base (mixed.ranges put.initialized i)

theorem signed_value (i : Input) :
    signedValue i = windowValue true 3 (replaced i / 4096) := by
  have read := high.result_eq _ (covered.ranges replaceAll.initialized i)
  rw [FieldAccess.observe,high.point_eq,Option.bind_some,
    Packed.read_of_admits (high.admits (covered.ranges replaceAll.initialized i)),offsets.1] at read
  have eq := Option.some.inj read
  change windowValue true 3 ((extracted i).fdiv 16) = signedValue i at eq
  rw [Int.fdiv_eq_ediv_of_nonneg _ (by decide),(byte_values i).2,
    Int.ediv_ediv_of_nonneg (by decide)] at eq
  exact eq.symm

theorem changed_argument :
    let i : Input := (37,⟨1,by decide⟩)
    changed i = 112 ∧ wordValue i = 28709 ∧ extracted i = 255 ∧ signedValue i = -1 := by
  decide +kernel

/-- An independent initial value cannot replace the stored byte. -/
theorem no_stale_word : ¬ high.CarrierAfter whole changed carrierBefore := by
  intro h
  rcases FieldAccess.CarrierAfter.admissible_iff.mp h with same | separate | mixed
  · exact wider.1 same.1
  · exact wider.2 separate.1
  · have agree := (mixed.2 (37,⟨1,by decide⟩)).2 1 (by decide) (by decide)
    exact (by decide : (0 : Fin 256) ≠ 112) agree

end Examples.PackedCall.Overlap.Bytes

namespace Examples.PackedWriter
open LeanC LeanC.Clight LeanC.Clight.ObjectModel LeanC.Native.Aggregate
open Examples.NativeComposite Examples.NativeUpdates Examples.NativeResources.Field
open Examples.CopyIndex (leafCounts countLaw)

/-- Reuse the very same struct, union and member selection as the local
example. Only the expression supplied to the first selector changes. -/
def body := selectFrom (Packed.origin Container .u64)

theorem writer : Packed.Writer Container .u64 .u16 5 body [1,0,2] false 6 false table :=
  ⟨⟨selectionFrom _,⟨⟨⟨⟨rfl,rfl⟩,_,rfl,rfl,rfl,rfl⟩,_,rfl,rfl,rfl,rfl⟩,_,rfl,rfl,rfl,rfl⟩,
    selectedField.unique,selectedField.fits⟩,rfl⟩

abbrev scope := [Container,CUInt64Type,CFunctionType (Packed.params Container .u64) false CInt16Type]
def fn : Packed.FunctionRef scope Container .u64 .u16 5 := ⟨2,rfl⟩
def obj : CVarRef (ScopedDraft scope) Container := ⟨0,rfl⟩
def arg : CVarRef (ScopedDraft scope) CUInt64Type := ⟨1,rfl⟩
abbrev before (i : Input) := raw i.1
abbrev input (i : Input) := i.2.val
abbrev Call (ctx : ScopedDraft scope) := writer.Prepared ctx fn obj arg before input

theorem admitted : Call (CExpr.constantLimits scope) :=
  writer.prepareConstant fn obj arg (fun i => initialized i.1) (fun i => i.2.property)

theorem limits_iff (work cells : Nat) :
    Call ((ScopedDraft.empty scope).requiring (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ cells)) ↔
      16 ≤ work ∧ 2 ≤ cells := admitted.fits_iff work cells

/-- Six field selections, two dereferences, one store, one return and
one dispatch. The model supplies the prices, never the total. -/
def observations := {leafCounts with load := fun _ => ⟨1⟩, field := fun _ _ _ => ⟨1⟩}

theorem observation_limit (limit : Nat) :
    Call ((CExpr.constantLimits scope).limiting (writer.prices fn observations) countLaw ⟨limit⟩) ↔
      11 ≤ limit := admitted.limiting_iff observations countLaw ⟨limit⟩

theorem position : writer.point = (10,0) := by decide

theorem answer (i : Input) : windowValue false 5 (input i) = input i % 32 := by
  change (input i - 0).fmod 32 + 0 = _
  rw [Int.sub_zero,Int.fmod_eq_emod_of_nonneg _ (by decide),Int.add_zero]

theorem neighbor (i : Input) (j : Nat) (outside : 5 ≤ j) :
    (Packed.replace 0 5 (before i) (input i)).toNat.testBit j = (before i).toNat.testBit j := by
  rw [Packed.bit,ite_eq_right (fun h => Nat.not_lt_of_le outside h.2)]

end Examples.PackedWriter

namespace Examples.PackedWriter.Word
open LeanC LeanC.Clight LeanC.Clight.ObjectModel LeanC.Native.Aggregate
open Examples.NativeUpdates (Input)
open Examples.PackedCall.Overlap (Choice views)
open Examples.PackedCall.Overlap.Bytes (upper partFrom partPath highAt wholeAt widerAt readWhole)
open Examples.CopyIndex (countLaw)

abbrev slots := [Choice,CUInt64Type,CFunctionType (Packed.params Choice .u64) false CInt8Type]
def ref : Packed.FunctionRef slots Choice .u64 .s8 3 := ⟨2,rfl⟩
def localObject : CVarRef (ScopedDraft slots) Choice := ⟨0,rfl⟩
def argument : CVarRef (ScopedDraft slots) CUInt64Type := ⟨1,rfl⟩

theorem put : Packed.Writer Choice .u64 .s8 3 (partFrom (Packed.origin Choice .u64)) [2,2] true 9 false views :=
  ⟨⟨partPath _,⟨⟨⟨rfl,rfl⟩,_,rfl,rfl,rfl,rfl⟩,_,rfl,rfl,rfl,rfl⟩,
    (highAt localObject).unique,(highAt localObject).fits⟩,rfl⟩

abbrev Write (ctx : ScopedDraft slots) := put.Prepared ctx ref localObject argument upper input

theorem prepared : Write (CExpr.constantLimits slots) :=
  put.prepareConstant ref localObject argument
    (fun i => Examples.SignedSlice.valid (Packed.byteAt (before i) 1)) (fun i => i.2.property)

abbrev changed := (highAt localObject).updated upper input
def word (i : Input) := (highAt localObject).merge (wholeAt localObject) (changed i) (Packed.byteAt (before i))

theorem carrier : (highAt localObject).CarrierAfter (wholeAt localObject) changed word :=
  .overlap (widerAt localObject) (fun i => Packed.byteAt (before i))

def result (i : Input) := (wholeAt localObject).result _ (carrier.ranges prepared.initialized i)

theorem pair : prepared.ThenRead (highAt localObject) (wholeAt localObject) word result :=
  prepared.thenReadConstant carrier

abbrev Both (ctx : ScopedDraft slots) :=
  ∃ h : Write ctx, h.ThenRead (highAt localObject) (wholeAt localObject) word result

theorem limits (work cells : Nat) :
    Both ((CExpr.constantLimits slots).requiring
      (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ cells)) ↔ 16 ≤ work ∧ 2 ≤ cells :=
  pair.fits_iff work cells

theorem counted (limit : Nat) :
    Both ((CExpr.constantLimits slots).limiting (put.prices ref observations) countLaw ⟨limit⟩) ↔
      10 ≤ limit := by
  refine (pair.limiting_iff observations countLaw ⟨limit⟩).trans ?_
  change (9 ≤ limit ∧ 1 ≤ limit ∧ 10 ≤ limit) ↔ _
  omega

/-- The second view gets the upper byte from the new word and the lower
byte from the original caller. The call result observes three signed bits. -/
theorem joined (i : Input) : result i = before i % 256 + 256 * changed i := by
  rw [result,readWhole]
  have range := Packed.range ((highAt localObject).admits (prepared.initialized i)) (input i)
  change 0 ≤ changed i ∧ changed i < 256 at range
  change (↑(before i % 256).toNat + 256 * (↑(changed i % 256).toNat + 256 * 0) : Int) = _
  omega

theorem different :
    let i : Input := (37,⟨7,by decide⟩)
    windowValue true 3 (input i) = -1 ∧ changed i = 112 ∧ result i = 28709 := by
  decide +kernel

theorem no_stale_read : ¬ ∃ z, prepared.ThenRead (highAt localObject) (wholeAt localObject) before z := by
  rintro ⟨_,bad⟩
  rcases FieldAccess.CarrierAfter.admissible_iff.mp bad.carrier with same | separate | mix
  · exact (widerAt localObject).1 same.1
  · exact (widerAt localObject).2 separate.1
  · have eq := (mix.2 (37,⟨7,by decide⟩)).2 1 (by decide)
      (by unfold FieldAccess.ContainsByte; decide +kernel)
    exact (by decide : (0 : Fin 256) ≠ 112) eq

end Examples.PackedWriter.Word
