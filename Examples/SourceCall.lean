import Examples.Resources
import Examples.AllocationOperands
import Examples.SourceArrayField
import LeanC.CallIndex
import LeanC.BinaryInteger
import Examples.SourceObjects

namespace Examples.SourceCall
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native
open LeanC.Native.Aggregate LeanC.Native.IntegerCall
open Examples.NativeArrayField

def reverseRef : Callee slots .u8 .s64 := ⟨2,rfl⟩

def clipped (i : Input) : Int := (index i).val
def reversed (i : Input) : Fin 3 := ⟨2 - (index i).val,by omega⟩

/-- Pass a guarded I32 through a U8 parameter and return a signed I64. -/
def arg : Body .u8 .u8 clipped (fun i => convertInt .u8 (clipped i)) :=
  .temp _ ⟨0,rfl⟩ (fun _ => rfl) (fun _ => convert_range _ _)

def reverseBody : Body .u8 .s64 clipped (fun i => (reversed i).val) := by
  let diff := CheckedInteger.ring .differenceOp (.literal .s64 2) arg (by
    intro i _
    unfold clipped
    generalize index i = j
    revert j
    decide)
  refine ⟨diff.term,fun i => ?_⟩
  have run := diff.evaluates i
  have same : CheckedInteger.arithmeticResult .s64
      (CheckedInteger.mathResult .differenceOp .s64 2 (convertInt .u8 (clipped i))) =
      (reversed i).val := by
    simp only [clipped,reversed]
    generalize index i = j
    revert j
    decide
  rw [← same]
  exact run

theorem callReady : Prepared limits guardIndex bindings clipped reverseRef reverseBody :=
  prepareConstant guardIndex (fun i => ⟨_,selected i⟩) reverseRef reverseBody

theorem ready (vs : Values) :
    selectedArray.PreparedCall limits (fun _ j => some (data vs j)) guardIndex
      bindings clipped reverseRef reverseBody reversed (fun i => data vs (reversed i)) :=
  selectedArray.prepareCallConstant callReady (fun _ => rfl) (ArrayAccess.reads (fun _ => data_valid vs))


abbrev budget (work cells : Nat) :=
  (ScopedDraft.empty slots).requiring (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ cells)

abbrev Allowed (vs : Values) (work cells : Nat) :=
  selectedArray.PreparedCall (budget work cells) (fun _ j => some (data vs j)) guardIndex
    bindings clipped reverseRef reverseBody reversed (fun i => data vs (reversed i))

theorem fits_iff (vs : Values) (work cells : Nat) :
    Allowed vs work cells ↔ 18 ≤ work ∧ 1 ≤ cells := by
  constructor
  · intro h
    exact h.resources.accepted.2 0
  · rintro ⟨w,c⟩
    refine ⟨⟨⟨.derive ⟨trivial,fun _ => ⟨?_,?_⟩⟩,inferInstance,fun i => ⟨_,selected i⟩⟩,
      .derive ⟨trivial,fun _ => ⟨?_,c⟩⟩,(fun _ => True.intro)⟩,fun _ => rfl,(ready vs).read,
      .derive ⟨trivial,fun _ => ⟨w,c⟩⟩⟩
    · exact Nat.le_trans (by exact Nat.le_of_ble_eq_true rfl) w
    · exact Nat.zero_le _
    · exact Nat.le_trans (by exact Nat.le_of_ble_eq_true rfl) w

end Examples.SourceCall

namespace Examples.IntegerSum
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.IntegerCall

abbrev Kinds := [IntKind.u8, .u16]
abbrev Inputs := ParamValues Kinds

def values {x y : Int} (a : InRange .u8 x) (b : InRange .u16 y) : Inputs
  | ⟨0,_⟩ => ⟨x,a⟩
  | ⟨1,_⟩ => ⟨y,b⟩

def sum (v : Inputs) : Int := (v 0).val + (v 1).val

private theorem widened (v : Inputs) :
    InRange .s32 (v 0).val ∧ InRange .s32 (v 1).val ∧ InRange .s32 (sum v) := by
  have a : 0 ≤ (v 0).val ∧ (v 0).val < 256 := (v 0).property
  have b : 0 ≤ (v 1).val ∧ (v 1).val < 65536 := (v 1).property
  change (-2147483648 ≤ (v 0).val ∧ (v 0).val < 2147483648) ∧
    (-2147483648 ≤ (v 1).val ∧ (v 1).val < 2147483648) ∧
    (-2147483648 ≤ sum v ∧ sum v < 2147483648)
  unfold sum
  omega

private theorem promoted (v : Inputs) :
    CheckedInteger.mathResult .sumOp .s32 (v 0).val (v 1).val = sum v := by
  rw [CheckedInteger.mathResult,convert_preserves (widened v).1,convert_preserves (widened v).2.1]
  rfl

/-- The expression and conversions are inferred from the parameter positions.
The only mathematical obligation is that the sum fits signed I32. -/
def body : BodyFor Kinds .s32 id sum := by
  let addition := CheckedInteger.ring .sumOp (argument (ks := Kinds) id 0)
    (argument (ks := Kinds) id 1) (by
      intro v _
      change InRange .s32 (CheckedInteger.mathResult .sumOp .s32 (v 0).val (v 1).val)
      rw [promoted]
      exact (widened v).2.2)
  refine ⟨addition.term,fun v => ?_⟩
  rw [← promoted v]
  exact addition.evaluates v

theorem ready : body.scalar.Prepared (CExpr.constantLimits (parameterTypes Kinds)).forReturn := by
  letI : Nonempty Inputs := ⟨values (x := 0) (y := 0) (by decide) (by decide)⟩
  exact prepareScalarConstant body.scalar

def callee := definition body ready

theorem contract (n : Nat) : callee.Executable ∧ callee.bodyTime n = 5 ∧
    callee.declaredTime n = 6 ∧ callee.declaredMem n = 2 :=
  ⟨.defined,rfl,(costs body ready n).1,(costs body ready n).2⟩

/-- The sum fits five units of work as an expression. Its return
requires one more unit and both parameter cells in the same context. -/
theorem activation_fits (work cells : Nat) :
    body.scalar.Prepared ((ScopedDraft.empty (parameterTypes Kinds)).requiring
      (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ cells)).forReturn ↔
      6 ≤ work ∧ 2 ≤ cells :=
  (scalar_fits_iff body.scalar work cells).trans
    ⟨fun h => h.2,fun h => ⟨ready.domain,h⟩⟩

end Examples.IntegerSum

namespace Examples.SourceCall
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.IntegerCall
open Examples.NativeArrayField

def identityRef : Callee slots .s32 .s32 := ⟨3,rfl⟩
def identityBody : Body .s32 .s32 clipped (fun i => convertInt .s32 (clipped i)) :=
  argument (ks := [.s32]) (fun i => singleton .s32 (clipped i)) 0

theorem identityReady : Prepared limits guardIndex bindings clipped identityRef identityBody :=
  prepareConstant guardIndex (fun i => ⟨_,selected i⟩) identityRef identityBody

abbrev monitoredLimits := CContext.setResource limits (Examples.NativeResources.EventLimit.mk 0)

theorem identityIndex (vs : Values) :
    selectedArray.PreparedCall monitoredLimits (fun _ j => some (data vs j)) guardIndex
      bindings clipped identityRef identityBody index (fun i => data vs (index i)) := by
  have h := selectedArray.prepareCallConstant (values := fun _ : Input => fun j => some (data vs j))
    (value := fun i => data vs (index i)) identityReady
    (index := index) (fun i => convert_preserves (show InRange .s32 (clipped i) from (selected i).range))
    (Aggregate.ArrayAccess.reads (fun _ => data_valid vs))
  exact ⟨⟨⟨h.call.arg.resources.transfer rfl,h.call.arg.domain,h.call.arg.defined⟩,
    h.call.resources.transfer rfl,(fun _ => True.intro)⟩,h.selected,h.read,h.resources.transfer rfl⟩

end Examples.SourceCall

namespace Examples.NativeVolatile
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native
open Examples.NativeResources (EventLimit)

/-- Two signed 32-bit inputs, one unsigned byte output, and two temporaries. -/
abbrev signed := ScalarDecl.integer (.fixed .s32)
abbrev byte := ScalarDecl.integer (.fixed .u8)
abbrev slots := [CTypeQualificationVolatile CInt32Type, CTypeQualificationVolatile CInt32Type,
  CTypeQualificationVolatile CUInt8Type, CInt32Type, CInt32Type,
  CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false CInt32Type,
  CFunctionType (CVarScope.cons CUInt8Type (.cons CUInt16Type .nil)) false CInt32Type]
abbrev Scope := ScopedDraft slots
def flag : CVarRef Scope (CTypeQualificationVolatile signed.type) := ⟨0,rfl⟩
def data : CVarRef Scope (CTypeQualificationVolatile signed.type) := ⟨1,rfl⟩
def sink : CVarRef Scope (CTypeQualificationVolatile byte.type) := ⟨2,rfl⟩
abbrev ctx (n : Nat) := CContext.setResource (ScopedDraft.empty slots) (EventLimit.mk n)

def missing : CheckedInteger Scope (fun _ : Unit => fun _ => none) (.fixed .s32) (fun _ => -1) :=
  .literal .s32 (-1)

abbrev Value := {x : Int // InRange .s32 x}
def bindings (z : Value) : IntegerBindings := fun j => if j = 4 then some (.s32,z.val) else none
def selected : CheckedInteger Scope bindings (.fixed .s32) Subtype.val :=
  .temp _ ⟨4,rfl⟩ (fun _ => rfl) (fun z => z.property)

def prototype : CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false CInt32Type := .mk

def choice : CExpr Scope CInt32Type :=
  .tern (Volatile.source (d := signed) flag) (Volatile.source (d := signed) data) missing.term.expr

def destination : CExpr Scope (CTypeQualificationVolatile byte.type) := .var sink

/-- The source contract includes the selected read, assignment and return.
The statement sequence still uses an assumed contract at the source level.
Its Clight implementation has a separate return theorem. -/
def sampleContract : CFunc.{0} :=
  let result := selected.term.expr
  let write := storeRhs result
  let work := CResource.seqCombine (choice.sequenceCost none destination write CExpr.work ⟨fun _ => 1⟩)
    (returnTime (exprTimeCost result))
  let cells := CResource.seqCombine (choice.sequenceCost none destination write CExpr.scratch CResource.zero)
    (returnMem (exprMemCost result))
  mkLeafFunc prototype work.val cells.val

abbrev Sample := CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false CInt32Type
def sampleRef : CVarRef Scope Sample := ⟨5,rfl⟩
def reading := sampleContract.invoke sampleRef rfl (fun i => Fin.elim0 i)

/-- Only a volatile read conversion contributes a read event. The store
has its own event charge. The branch combines its arms by maximum. -/
private def readCharge {α β : Type} : ValidCast α β → EventLimit
  | .readInteger .. | .readChar | .readFloat _ => ⟨1⟩
  | _ => CResource.zero

/-- Charge only the branch that runs. Sequential event counts add,
including when a call occurs inside a converted argument. -/
def eventLaw : SourceLaw EventLimit where
  covers a b := a.count ≤ b.count
  selected := id
  merge _ _ := ⟨Nat.le_max_left _ _,Nat.le_max_right _ _⟩
  refl _ := Nat.le_refl _
  trans := Nat.le_trans
  empty _ := Nat.zero_le _
  seq := Nat.add_le_add
  yes _ h := Nat.le_trans h (Nat.le_max_left _ _)
  no _ h := Nat.le_trans h (Nat.le_max_right _ _)

/-- Prices for this example's volatile reads, its one kind of store and
its declared callees. Pure arithmetic and return are silent. -/
def prices (calls : List Type → CallSite → EventLimit) : SourceCharges EventLimit where
  literal _ := ⟨0⟩
  variableAt _ _ := ⟨0⟩
  address _ _ := ⟨0⟩
  unary _ _ _ := ⟨0⟩
  binary _ _ _ _ := ⟨0⟩
  conversion := readCharge
  pointerAdd _ _ := ⟨0⟩
  load _ := ⟨0⟩
  index _ _ _ := ⟨0⟩
  field _ _ _ := ⟨0⟩
  invoke := calls
  dispatch := ⟨0⟩
  store _ := ⟨1⟩
  returning _ := ⟨0⟩
  -- Heap primitives use ordinary storage, with no volatile access.
  reserve _ _ := ⟨0⟩
  copyPrefix _ _ _ := ⟨0⟩
  release _ := ⟨0⟩

def sampleEvents : EventLimit :=
  SourceCosts.seq (choice.operationCharges none)
    (destination.operationCharges (storeRhs selected.term.expr)) (prices fun _ _ => ⟨0⟩)

end Examples.NativeVolatile

namespace Examples.IntegerSum
open LeanC LeanC.Native
open Examples.NativeResources (EventLimit)
open Examples.NativeVolatile (Scope slots sampleRef reading sampleEvents ctx prices eventLaw)

abbrev params := IntegerCall.parameters Kinds
def ref : CVarRef Scope (CFunctionType params false CInt32Type) := ⟨6,rfl⟩
def operands (j : Fin (IntegerCall.parameterTypes Kinds).length) :
    @CExpr Scope _ ((IntegerCall.parameterTypes Kinds).get j) (params.witnessAt j) :=
  match j with
  | ⟨0,_⟩ => (.cast reading (.integer .I8 false) : CExpr Scope CUInt8Type)
  | ⟨1,_⟩ => (.cast reading (.integer .I16 false) : CExpr Scope CUInt16Type)

def invocation := callee.invoke ref rfl operands

/-- This scope has a sampler and a pure addition. The linked example
proves the projected counts bound the actual histories of these calls. -/
def model := prices fun _ site =>
  if site.slot = sampleRef.toNat then sampleEvents else ⟨0⟩

def eventBound := invocation.operationCharges none model

theorem source_cost (n : Nat) : exprTimeFn invocation n = 31 ∧ exprMemFn invocation n = 2 ∧
    sampleEvents.count = 3 ∧ eventBound.count = 6 := ⟨rfl,rfl,rfl,rfl⟩

abbrev budget (work cells : Nat) :=
  (ctx 0).requiring (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ cells)

abbrev limited (c : Scope) (cap : Nat) := c.limiting model eventLaw ⟨cap⟩

abbrev Admitted (c : Scope) (cap : Nat) :=
  CExpr.ResourceProof (limited c cap) invocation

theorem fits_iff (work cells cap : Nat) :
    Admitted (budget work cells) cap ↔ 31 ≤ work ∧ 2 ≤ cells ∧ 6 ≤ cap := by
  constructor
  · intro cost
    have fits := cost.accepted.2 0
    exact ⟨fits.1,fits.2,cost.additional.2⟩
  rintro ⟨w,c,e⟩
  exact .derive ⟨trivial,fun _ => ⟨w,c⟩⟩ ⟨trivial,e⟩

theorem admitted : Admitted (budget 31 2) 6 :=
  sourceResources

theorem accounted (work cells cap : Nat) :
    callee.Accounted (limited (budget work cells) cap) ref.toNat :=
  sourceCosts

variable {work cells cap : Nat}

/-- The same three requested bounds hold on either inner call. -/
theorem Admitted.sample (permit : Admitted (budget work cells) cap) :
    CExpr.ResourceProof (limited (budget work cells) cap) reading := by
  obtain ⟨t,m,e⟩ := (fits_iff _ _ _).mp permit
  exact .derive ⟨trivial,fun _ => ⟨Nat.le_trans (by decide : 11 ≤ 31) t,
      Nat.le_trans (by decide : 0 ≤ 2) m⟩⟩
    ⟨trivial,Nat.le_trans (by decide : 3 ≤ 6) e⟩

open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native.Resource

/-- A third sample is the left operand. The entire call above supplies the
right operand. Both operands convert to unsigned 32 bits before arithmetic. -/
def binary (op : RingOp) :=
  (BinaryInteger.ring (k := .u32) op rfl).source
    (.cast reading (.integer .I32 false)) (.cast invocation (.integer .I32 false))

abbrev BinaryAdmitted (op : RingOp) (c : Scope) (cap : Nat) :=
  CExpr.ResourceProof (limited c cap) (binary op)

theorem binary_fits_iff (op : RingOp) (work cells cap : Nat) :
    BinaryAdmitted op (budget work cells) cap ↔ 45 ≤ work ∧ 2 ≤ cells ∧ 9 ≤ cap := by
  cases op <;> constructor
  all_goals
    first
    | intro h
      exact ⟨(h.accepted.2 0).1,(h.accepted.2 0).2,h.additional.2⟩
    | rintro ⟨w,c,e⟩
      exact .derive ⟨trivial,fun _ => ⟨w,c⟩⟩ ⟨trivial,e⟩

theorem BinaryAdmitted.inner {op : RingOp} (permit : BinaryAdmitted op (budget work cells) cap) :
    Admitted (budget work cells) cap := by
  obtain ⟨t,m,e⟩ := (binary_fits_iff _ _ _ _).mp permit
  exact (fits_iff _ _ _).mpr ⟨Nat.le_trans (by decide) t,m,Nat.le_trans (by decide) e⟩

theorem binaryAdmitted (op : RingOp) : BinaryAdmitted op (budget 45 2) 9 :=
  (binary_fits_iff _ _ _ _).mpr (by decide)

end Examples.IntegerSum

namespace Examples.CopyIndex
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Static
open LeanC.Native.IntegerCall
open Examples.IntegerSum (Kinds sum)

/-- Shift the first two cells right. The first invocation returns the
original middle cell. The second returns the original first cell. -/
def advance : Returning lit (fun s => Copy.updated lit src middle (Copy.updated lit middle dst s))
    (fun s => convertInt .s32 (s dst)) :=
  ⟨.seq (.one (.copy middle dst)) (.one (.copy src middle)),.cell dst⟩

abbrev pairSlots := [Copy.Signature,CFunctionType (parameters Kinds) false CInt32Type]
def shiftRef : Copy.Callee pairSlots := ⟨0,rfl⟩
def sumRef : CVarRef (ScopedDraft pairSlots) (CFunctionType (parameters Kinds) false CInt32Type) := ⟨1,rfl⟩

def shifts (_ : Fin 1) : Copy.Producer pairSlots lit := ⟨shiftRef,advance⟩
def both (_ : Fin Kinds.length) : Fin 1 := 0

def inputs (i : Fin 3) := Copy.actualValues shifts Kinds both (data i)
def total (i : Fin 3) := sum (inputs i)

theorem ordered :
    (∀ i, (inputs i 0).val = 0 ∧ (inputs i 1).val = (i.val : Int)) ∧
    (∀ i, total i = (i.val : Int)) ∧
    (∀ i j, Copy.afterCalls shifts Kinds both (data i) j = (i.val : Int)) := by
  decide +kernel

def consume : BodyFor Kinds .s32 inputs total :=
  IntegerSum.body.atInputs inputs

abbrev limited (work cells : Nat) :=
  (ScopedDraft.empty pairSlots).requiring (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ cells)

theorem constant : Copy.Applied data shifts both consume.scalar sumRef (constantContext pairSlots) :=
  Copy.applyConstant data shifts both consume.scalar sumRef (by decide) (by decide)
    ready.admitted.writable ready.valid

theorem limits (work cells : Nat) :
    Copy.Applied data shifts both consume.scalar sumRef (limited work cells) ↔
      39 ≤ work ∧ 3 ≤ cells := by
  apply Iff.trans (Copy.applied_iff data shifts both consume.scalar sumRef work cells)
  constructor
  · exact fun h => ⟨h.2.2.2.2.2.2.1,(h.2.2.2.2.2.1 0).2⟩
  · rintro ⟨t,m⟩
    exact ⟨constant.unique,constant.distinct,ready.admitted.writable,ready.domain,ready.valid,
      fun _ => ⟨Nat.le_trans (by decide : 15 ≤ 39) t,m⟩,t,Nat.le_trans (by decide : 2 ≤ 3) m⟩

theorem allowed : Copy.Applied data shifts both consume.scalar sumRef (limited 39 3) :=
  (limits 39 3).mpr ⟨Nat.le_refl _,Nat.le_refl _⟩

/-- A second source resource counts writes, returns and dispatches.
Its rules do not depend on the target frame or instruction sequence. -/
def countLaw : SourceLaw ExactCount where
  covers a b := a.val ≤ b.val
  selected := id
  merge _ _ := ⟨Nat.le_max_left _ _,Nat.le_max_right _ _⟩
  refl _ := Nat.le_refl _
  trans := Nat.le_trans
  empty _ := Nat.zero_le _
  seq := Nat.add_le_add
  yes _ h := Nat.le_trans h (Nat.le_max_left _ _)
  no _ h := Nat.le_trans h (Nat.le_max_right _ _)

def counts (calls : List Type → CallSite → ExactCount) : SourceCharges ExactCount where
  literal _ := ⟨0⟩
  variableAt _ _ := ⟨0⟩
  address _ _ := ⟨0⟩
  unary _ _ _ := ⟨0⟩
  binary _ _ _ _ := ⟨0⟩
  conversion _ := ⟨0⟩
  pointerAdd _ _ := ⟨0⟩
  load _ := ⟨0⟩
  index _ _ _ := ⟨0⟩
  field _ _ _ := ⟨0⟩
  invoke := calls
  dispatch := ⟨1⟩
  store _ := ⟨1⟩
  returning _ := ⟨1⟩
  -- Reserve and release are atomic source primitives. The scalar
  -- target bounds byte writes by size_t even for a size-independent cap.
  reserve _ _ := ⟨0⟩
  copyPrefix _ _ _ := ⟨UInt64.size - 1⟩
  release _ := ⟨0⟩

/-- Both bodies are call-free. Derive the call prices from the existing
executable definitions. No operation counts are inputs to the model. -/
def leafCounts := counts (fun _ _ => ⟨0⟩)

def callerCounts := allowed.prices leafCounts

abbrev counting (cap : Nat) :=
  (limited 39 3).limiting callerCounts countLaw ⟨cap⟩

theorem counted_iff (cap : Nat) :
    Copy.Applied data shifts both consume.scalar sumRef (counting cap) ↔ 10 ≤ cap := by
  refine (allowed.limiting_iff leafCounts countLaw ⟨cap⟩).trans ?_
  exact ⟨fun h => h.2.2.2,fun bound => ⟨fun _ => Nat.le_trans (by decide : 4 ≤ 10) bound,
    Nat.zero_le _,Nat.le_trans (by decide : 1 ≤ 10) bound,bound⟩⟩

theorem counted : Copy.Applied data shifts both consume.scalar sumRef (counting 10) :=
  (allowed.limiting_iff leafCounts countLaw ⟨10⟩).mpr sourceCosts

/-- Increasing the outer cap cannot fix a model that silently prices
the table-writing function at zero. -/
theorem underpriced (cap : Nat) :
    ¬ Copy.Applied data shifts both consume.scalar sumRef
      ((limited 39 3).limiting leafCounts countLaw ⟨cap⟩) := by
  intro h
  have bad : 3 ≤ 0 := (h.accounted 0 0).2
  omega

namespace Mixed

/-- The domain contains every initialized three-element U16 table. -/
abbrev Input := {s : Contents lit // Valid lit s}
instance : Nonempty Input := ⟨⟨element lit.source,initial_valid lit⟩⟩

def finish : Returning lit (Copy.updated lit middle dst) (fun s => convertInt .s32 (s dst)) :=
  ⟨.one (.copy middle dst),.cell dst⟩

abbrev slots := [Copy.Signature,CFunctionType (parameters Kinds) false CInt32Type,Copy.Signature]
def target : CVarRef (ScopedDraft slots) (CFunctionType (parameters Kinds) false CInt32Type) := ⟨1,rfl⟩

/-- The first producer is the last declared slot. The second uses the
first declaration and consumes the middle cell written by the first. -/
def producers : Fin 2 → Copy.Producer slots lit
  | ⟨0,_⟩ => ⟨⟨2,rfl⟩,advance⟩
  | ⟨1,_⟩ => ⟨⟨0,rfl⟩,finish⟩

def pick (i : Fin Kinds.length) : Fin 2 := i
def reverse (i : Fin Kinds.length) : Fin 2 := ⟨1 - i.val,by omega⟩

def consumeAt (order : Fin Kinds.length → Fin 2) :
    BodyFor Kinds .s32 (fun s : Input => Copy.actualValues producers Kinds order s.val)
      (fun s => sum (Copy.actualValues producers Kinds order s.val)) :=
  IntegerSum.body.atInputs (fun s : Input => Copy.actualValues producers Kinds order s.val)

def inputs (s : Input) := Copy.actualValues producers Kinds pick s.val
def result (s : Input) := sum (inputs s)
abbrev consume := consumeAt pick

theorem narrowing :
    let s : Input := ⟨fun _ => 300,fun _ => by show InRange .u16 300; decide⟩
    (inputs s 0).val = 44 ∧ (inputs s 1).val = 300 ∧ result s = 344 := by
  decide +kernel

theorem ordered (s : Input) :
    (inputs s 0).val = convertInt .u8 (convertInt .s32 (s.val middle)) ∧
    (inputs s 1).val = convertInt .u16 (convertInt .s32 (s.val src)) ∧
    (∀ j, Copy.afterCalls producers Kinds pick s.val j = s.val src) := by
  refine ⟨rfl,rfl,?_⟩
  intro j
  match j with
  | ⟨0,_⟩ | ⟨1,_⟩ | ⟨2,_⟩ => rfl

/-- Different orders can have the same price but observably different results. -/
theorem order_matters :
    let s := element lit.source
    sum (Copy.actualValues producers Kinds pick s) = 2 ∧
    sum (Copy.actualValues producers Kinds reverse s) = 0 ∧
    Copy.afterCalls producers Kinds pick s dst = 2 ∧
    Copy.afterCalls producers Kinds reverse s dst = 0 ∧
    Copy.sumFor (Copy.sourceWork producers) Kinds pick =
      Copy.sumFor (Copy.sourceWork producers) Kinds reverse := by
  decide +kernel

abbrev budget (work cells : Nat) :=
  (ScopedDraft.empty slots).requiring (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ cells)

theorem constant : Copy.Applied Subtype.val producers pick consume.scalar target (constantContext slots) :=
  Copy.applyConstant _ _ _ _ _ (by decide) (by decide) ready.admitted.writable Subtype.property

theorem reversed : Copy.Applied Subtype.val producers reverse (consumeAt reverse).scalar target
    (constantContext slots) :=
  Copy.applyConstant _ _ _ _ _ constant.unique constant.distinct constant.writable Subtype.property

theorem limits (work cells : Nat) :
    Copy.Applied Subtype.val producers pick consume.scalar target (budget work cells) ↔
      34 ≤ work ∧ 3 ≤ cells := by
  apply Iff.trans (Copy.applied_iff Subtype.val producers pick consume.scalar target work cells)
  constructor
  · exact fun h => ⟨h.2.2.2.2.2.2.1,(h.2.2.2.2.2.1 0).2⟩
  · rintro ⟨t,m⟩
    refine ⟨constant.unique,constant.distinct,constant.writable,inferInstance,Subtype.property,?_,
      t,Nat.le_trans (by decide : 2 ≤ 3) m⟩
    have fits : ∀ j, 5 * Copy.writes (producers j).body.action + 5 ≤ 34 := by decide
    exact fun j => ⟨Nat.le_trans (fits j) t,m⟩

theorem allowed : Copy.Applied Subtype.val producers pick consume.scalar target (budget 34 3) :=
  (limits 34 3).mpr ⟨Nat.le_refl _,Nat.le_refl _⟩

abbrev counting (cap : Nat) :=
  (budget 34 3).limiting (allowed.prices leafCounts) countLaw ⟨cap⟩

theorem counted_iff (cap : Nat) :
    Copy.Applied Subtype.val producers pick consume.scalar target (counting cap) ↔ 9 ≤ cap := by
  refine (allowed.limiting_iff leafCounts countLaw ⟨cap⟩).trans ?_
  constructor
  · exact fun h => h.2.2.2
  · intro bound
    refine ⟨?_,Nat.zero_le _,Nat.le_trans (by decide : 1 ≤ 9) bound,bound⟩
    intro j
    apply Nat.le_trans _ bound
    revert j
    decide +kernel

theorem counted : Copy.Applied Subtype.val producers pick consume.scalar target (counting 9) :=
  (allowed.limiting_iff leafCounts countLaw ⟨9⟩).mpr ⟨by simp only [countLaw]; decide +kernel,sourceCosts⟩

/-- The same definition can be called twice, but two bodies cannot
claim a single slot, even when both prototypes coincide. -/
def colliding (i : Fin 2) : Copy.Producer slots lit := {producers i with slot := ⟨0,rfl⟩}

theorem collision_denied (ctx : ScopedDraft slots) :
    ¬ Copy.Applied Subtype.val colliding pick consume.scalar target ctx := by
  intro h
  exact (by decide : (0 : Fin 2) ≠ 1) (h.unique 0 1 rfl)

end Mixed

end Examples.CopyIndex

namespace Examples.IntegerSum
open LeanC LeanC.Native
open Examples.CopyIndex (countLaw leafCounts)
open Examples.NativeVolatile (reading eventLaw)

/-- The same invocation under two source models. One counts observable
events and the other counts dispatches in this call tree. -/
def dispatches : SourceCharges ExactCount :=
  {leafCounts with
    store := fun _ => ⟨0⟩
    returning := fun _ => ⟨0⟩
    copyPrefix := fun _ _ _ => ⟨0⟩}

theorem stacked_iff (work cells events calls : Nat) :
    CExpr.ResourceProof ((limited (budget work cells) events).limiting dispatches countLaw ⟨calls⟩)
      invocation ↔ (31 ≤ work ∧ 2 ≤ cells ∧ 6 ≤ events) ∧ 3 ≤ calls := by
  exact (CExpr.ResourceProof.limiting_iff countLaw dispatches).trans
    (and_congr_left' (fits_iff _ _ _))

theorem stacked :
    CExpr.ResourceProof ((limited (budget 31 2) 6).limiting dispatches countLaw ⟨3⟩)
      invocation := sourceResources

theorem repeated :
    let c := limited (budget 31 2) 3
    CExpr.ResourceProof c reading ∧
      ¬ CExpr.SequenceProof c reading none reading none := by
  intro c
  refine ⟨.derive ⟨trivial,fun _ => ⟨Nat.le_of_ble_eq_true rfl,Nat.zero_le _⟩⟩ ⟨trivial,Nat.le_refl _⟩,?_⟩
  intro h
  have bad : 6 ≤ 3 := h.additional.2
  omega

/-- The consumer has no calls and no writes, but it still returns.
A zero cap accepts its expression and excludes its activation. -/
theorem return_required :
    let c := (ScopedDraft.empty (IntegerCall.parameterTypes Kinds)).limiting leafCounts countLaw ⟨0⟩
    CExpr.ResourceProof c body.term.expr ∧ ¬ CExpr.ResourceProof c.forReturn body.term.expr := by
  intro c
  refine ⟨.derive trivial ⟨trivial,Nat.le_refl _⟩,?_⟩
  intro h
  have bad : 1 ≤ 0 := h.additional.2.2
  omega

end Examples.IntegerSum


namespace Examples.BodyAdmission.Registry
open LeanC
open Examples.CopyIndex (countLaw leafCounts)

/-- The same source model counts a return and a dispatch. The registry
supplies the return charge automatically. -/
abbrev countedCaller (limit : Nat) :=
  (caller 4).limiting (admitted.prices leafCounts) countLaw ⟨limit⟩

theorem counted_iff (limit : Nat) :
    admitted.PreparedCall (countedCaller limit) 0 safeBody ↔ 2 ≤ limit :=
  guarded_call.limiting_iff leafCounts countLaw ⟨limit⟩

theorem counted : admitted.PreparedCall (countedCaller 2) 0 safeBody :=
  (counted_iff 2).mpr (Nat.le_refl _)

theorem underpriced (limit : Nat) :
    ¬ admitted.PreparedCall ((caller 4).limiting leafCounts countLaw ⟨limit⟩) 0 safeBody := by
  intro c
  have impossible : 1 ≤ 0 := (c.accounted 0).2
  omega

namespace Stored

abbrev counting (limit : Nat) :=
  (caller 5).limiting (registry.prices leafCounts) countLaw ⟨limit⟩

/-- One dispatch and two returns. Even pricing the stored function
directly with a zero default for callees recovers all three charges. -/
theorem price : ((guardCall.store guardEntry.ready).price .caller 0 leafCounts).val = 3 := rfl

theorem count_iff (limit : Nat) :
    (∃ c : registry.PreparedCall (counting limit) 0 safeBody, c.Entry) ↔ 3 ≤ limit := by
  refine (guardEntry.limiting_iff leafCounts countLaw ⟨limit⟩).trans ?_
  change (2 ≤ limit ∧ 3 ≤ limit) ↔ _
  omega

theorem undercharged (limit : Nat) :
    ¬ ∃ c : registry.PreparedCall ((caller 5).limiting leafCounts countLaw ⟨limit⟩) 0 safeBody, c.Entry := by
  rintro ⟨c,_⟩
  exact (by decide : ¬ (1 : Nat) ≤ 0) (c.accounted 0).2

/-- Reprice the earlier caller in a new model. Lookup charges slot 3
for the dispatch and two returns already present in that definition. -/
abbrev nestedCounting (limit : Nat) :=
  (outerContext 7).limiting (fourReady.spec.prices leafCounts 0) countLaw ⟨limit⟩

def countedOuter := middle.call four (nestedCounting 5) 3

theorem nested_price :
    (countedOuter.definition.price countedOuter.executable 0 leafCounts).val = 5 ∧
    (outer.definition.price outer.executable 0 leafCounts).val = 5 := ⟨rfl,rfl⟩

theorem nested_short :
    ¬ CExpr.ResourceProof ((nestedCounting 4).forActivation 0)
      (safeBody.callAt (middle.binding (p := four) (slot := 3) rfl).ref
        middle.definition.declaredTime middle.definition.declaredMem) := by
  intro h
  exact (by decide : ¬ (5 : Nat) ≤ 4) h.additional.2.2

theorem nested_underpriced (limit : Nat) :
    ¬ middle.definition.Accounted ((outerContext 7).limiting leafCounts countLaw ⟨limit⟩) 3 := by
  intro h
  exact (by decide : ¬ (3 : Nat) ≤ 0) (h 0).2

namespace Arithmetic

open CExpr.ComputesScalar

abbrev counted (cap : Nat) :=
  (limits 18).limiting (installed.spec.prices leafCounts 0) countLaw ⟨cap⟩

def countedTotal (cap : Nat) :=
  difference
    (invokeAt (.base (body := entryBody)) prior (counted cap) 2 .s32 (fun _ : Unit => ()))
    (invokeAt middle prior (counted cap) 3 .s32 (fun _ : Unit => ()))

/-- Two uses of slot 2 cost four dispatches and returns together. Slot 3
and its own callee contribute four more. The enclosing return costs one. -/
theorem count_iff (cap : Nat) : (countedTotal cap).Prepared ↔ 9 ≤ cap := by
  refine ⟨fun h => h.resources.additional.2.2,fun fits => ?_⟩
  exact (countedTotal cap).prepare (resources := .derive sourceCosts
    ⟨⟨trivial,Nat.le_trans (by decide : 8 ≤ 9) fits⟩,trivial,fits⟩)

theorem countedReady : (countedTotal 9).Prepared := (countedTotal 9).prepare

theorem price :
    (entry.price .computed 0 leafCounts).val = 9 ∧
    ((CFunc.withComputed _ countedReady).price .computed 0 leafCounts).val = 9 := ⟨rfl,rfl⟩

abbrev twiceCounted (cap : Nat) :=
  (budget 40).limiting (fiveReady.spec.prices leafCounts 0) countLaw ⟨cap⟩

/-- Two invocations of the computed return, each with nine internal
charges and its own dispatch. The caller pays its return once. -/
theorem twice_count_iff (cap : Nat) : (twice (twiceCounted cap)).Prepared ↔ 21 ≤ cap := by
  refine ⟨fun h => h.resources.additional.2.2,fun fits => ?_⟩
  exact (twice (twiceCounted cap)).prepare (resources := .derive sourceCosts
    ⟨⟨trivial,Nat.le_trans (by decide : 20 ≤ 21) fits⟩,trivial,fits⟩)

theorem extraReady : (twice (twiceCounted 21)).Prepared := (twice (twiceCounted 21)).prepare

/-- Omitting the body from the price list fails admission even when
the caller appears to fit under the supplied (incorrect) model. -/
theorem twice_underpriced (cap : Nat) :
    ¬ (twice ((budget 40).limiting leafCounts countLaw ⟨cap⟩)).Prepared := by
  intro admitted
  exact (by decide : ¬ (9 : Nat) ≤ 0) admitted.accounted.1.2.2

theorem twice_price :
    (twiceEntry.price .computed 0 leafCounts).val = 21 ∧
    ((CFunc.withComputed _ extraReady).price .computed 0 leafCounts).val = 21 := ⟨rfl,rfl⟩

open LeanC.Clight.IntegerModel

abbrev controlBudget (work cap : Nat) :=
  (budget work).limiting (fiveReady.spec.prices leafCounts 0) countLaw ⟨cap⟩

def positive (work cap : Nat) (A : Type) :=
  invokeAt (.base (body := entryBody)) five (controlBudget work cap) 2 .s32 (fun _ : A => ())

def zeroCall (work cap : Nat) (A : Type) :=
  invokeAt (.base (body := safeBody)) five (controlBudget work cap) 0 .s32 (fun _ : A => ())

/-- The left operand returns zero. Its nonzero domain is empty, so even
the proof of division by zero here cannot be used as a standalone body. -/
def unreachableQuotient (work cap : Nat) :=
  let A := { _i : Unit // (0 : Int) ≠ 0 }
  binary (z := fun _ => 0) (.division (k := .s32) .quotient rfl)
    (positive work cap A) (zeroCall work cap A) (fun i => (i.property rfl).elim)

theorem unreachable_alone (work cap : Nat) : ¬ (unreachableQuotient work cap).Prepared := by
  rintro ⟨⟨i⟩,_⟩
  exact i.property rfl

/-- The guard skips the quotient, then calls slot 2. The conditional
promotes U8 to I32 and skips slot 4. A final call follows the join. -/
def guardedSum (work cap : Nat) :=
  let test := lor (land (zeroCall work cap Unit) (unreachableQuotient work cap))
    (positive work cap { _i : Unit // (0 : Int) = 0 })
  let yes := convert .u8 (positive work cap { _i : Unit // (1 : Int) ≠ 0 })
  let no := ready.invoke five (controlBudget work cap) 4 (fun _ : { _i : Unit // (1 : Int) = 0 } => ())
  binary (z := fun _ => 74) (.ring .sumOp rfl) (select test yes no) (positive work cap Unit)
    (fun _ => by change ringAt .sumOp .s32 37 37 = some 74; decide +kernel)

theorem guarded_iff (work cap : Nat) : (guardedSum work cap).Prepared ↔ 40 ≤ work ∧ 21 ≤ cap := by
  refine ⟨fun h => ⟨(h.resources.accepted.2.2 0).1,h.resources.additional.2.2⟩,fun ⟨w,c⟩ => ?_⟩
  exact (guardedSum work cap).prepare (resources := .derive
    ⟨⟨trivial,fun _ => ⟨Nat.le_trans (by decide : 39 ≤ 40) w,Nat.le_refl _⟩⟩,
      trivial,fun _ => ⟨w,Nat.le_refl _⟩⟩
    ⟨⟨trivial,Nat.le_trans (by decide : 20 ≤ 21) c⟩,trivial,c⟩)

theorem controlReady : (guardedSum 40 21).Prepared := (guardedSum 40 21).prepare
def controlEntry := CFunc.withComputed _ controlReady
def controlProgram := five.addEntry controlEntry
theorem controlChecked : controlProgram.ScalarRegistry := fiveReady.appendComputed _ controlReady

/-- Seven static references, four executed dispatches in this frame.
The selected work includes the enclosing return. -/
theorem guarded_costs (n : Nat) :
    controlEntry.calls.map CallSite.slot = [0,2,0,2,2,4,2] ∧
    programWorstTime controlProgram n = 40 ∧ programWorstMem controlProgram n = 0 ∧
    (controlEntry.price .computed 0 leafCounts).val = 21 ∧ controlEntry.usage n 16 0 := by
  refine ⟨rfl,rfl,rfl,rfl,?_⟩
  apply controlReady.usage_of_path () (work := 15)
  let z := ((safeBody.pathCost (safeBody.bindings ()) n).seq (.exactCost 1 0)).seq .unit
  let p := ((CExpr.Usage.exactCost 0 0).seq (.exactCost 1 0)).seq .unit
  let guard := ((z.seq .unit).seq p).seq .unit
  let arm := ((p.seq .unit).seq .unit).seq .unit
  change (((guard.seq arm).seq p).seq .unit) 15 0
  simp only [guard,arm,z,p,safe_path n,CExpr.Usage.unit,CExpr.Usage.seq_exact]
  exact ⟨rfl,rfl⟩

end Arithmetic

end Stored

end Examples.BodyAdmission.Registry

namespace Examples.NativeScalar.Registry
open LeanC LeanC.Clight LeanC.Native.IntegerCall
open Examples.BodyAdmission.Registry (entryBody entryFunction)
open Examples.IntegerSum (Kinds Inputs)

/-- Keep the two declared parameters even though only slot zero is read.
The signature is identical to the sum's signature. -/
def first : BodyFor Kinds .s32 id (fun v => (v 0).val) :=
  (argument (ks := Kinds) id 0).promote

theorem firstReady : first.scalar.Prepared (CExpr.constantLimits (parameterTypes Kinds)).forReturn := by
  letI := IntegerSum.ready.domain
  exact prepareScalarConstant first.scalar

def base (work cells : Nat) : CProgram.{0} :=
  { mods := [⟨[entryFunction],[]⟩], main := 0, pool := [],
    requiresCost := fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ cells }

def helpers (work cells : Nat) :=
  (((base work cells).addFunction (scalarDefinition returning return_ready)).addFunction
    IntegerSum.callee).addFunction (definition first firstReady)

/-- Slot 1 determines the work threshold. Slots 2 and 3 determine the
space threshold, including the unused U16 in the last function. -/
theorem helper_iff (work cells : Nat) :
    (helpers work cells).ScalarRegistry ↔ 12 ≤ work ∧ 2 ≤ cells := by
  refine ⟨fun h => h.spec.cost 0,fun ⟨w,m⟩ => ?_⟩
  have root := ((base work cells).prepareExpressions entryBody
    (cost := fun _ => ⟨Nat.le_trans (by decide : 1 ≤ 12) w,Nat.zero_le _⟩)).registry
  have one := root.appendScalar returning return_ready
    (fun _ => ⟨w,Nat.le_trans (by decide : 1 ≤ 2) m⟩)
  have two := one.appendScalar IntegerSum.body.scalar IntegerSum.ready (fun _ => ⟨w,m⟩)
  exact two.appendScalar first.scalar firstReady (fun _ => ⟨w,m⟩)

theorem installed : (helpers 12 2).ScalarRegistry :=
  (helper_iff _ _).mpr ⟨Nat.le_refl _,Nat.le_refl _⟩

theorem slots_preserved (n : Nat) :
    (helpers 12 2).main = 0 ∧
    programFindFunc (helpers 12 2) ref.toNat = some (scalarDefinition returning return_ready) ∧
    (definition first firstReady).declaredMem n = 2 ∧
    (definition first firstReady).signature = IntegerSum.callee.signature ∧
    programFindFunc (helpers 12 2) 3 ≠ some IntegerSum.callee := by
  refine ⟨rfl,rfl,rfl,rfl,?_⟩
  intro eq
  have mismatch := congrArg (fun f => CFunc.declaredTime f n)
    (programFindFunc_unique (p := helpers 12 2) (slot := 3) (f := definition first firstReady) rfl eq)
  exact (by decide : (3 : Nat) ≠ 6) mismatch

open Examples.CopyIndex (leafCounts countLaw)

abbrev counted (work cells cap : Nat) :=
  (callerLimits work cells).limiting (installed.spec.prices leafCounts 0) countLaw ⟨cap⟩

theorem covered_price (work cells cap : Nat) :
    (scalarDefinition returning return_ready).Accounted (counted work cells cap) ref.toNat :=
  (installed.spec.scalarAccounted returning return_ready (slots_preserved 0).2.1
    (callerLimits work cells) leafCounts 0 countLaw ⟨cap⟩).mpr (fun _ => True.intro)

/-- The caller pays one dispatch and the callee's return, in addition
to meeting the original work and space requirements. -/
theorem counted_iff (work cells cap : Nat) :
    CExpr.ResourceProof (counted work cells cap) invocation ↔
      (15 ≤ work ∧ 1 ≤ cells) ∧ 2 ≤ cap := by
  exact (CExpr.ResourceProof.limiting_iff countLaw (installed.spec.prices leafCounts 0)).trans
    (and_congr_left' (call_fits _ _))

theorem counted_argument : Native.Control.Prepared (counted 15 1 2) (.integer actual.term)
    NativeControl.Wide.bindings Subtype.val :=
  ⟨sourceResources,actual_ready.domain,actual_ready.defined⟩

theorem underpriced (cap : Nat) :
    ¬ (scalarDefinition returning return_ready).Accounted
      ((callerLimits 15 1).limiting leafCounts countLaw ⟨cap⟩) ref.toNat :=
  fun paid => (by decide : ¬ (1 : Nat) ≤ 0) (paid 0).2


namespace Frames
open LeanC.Clight.IntegerModel CExpr.ComputesScalar

/-- The same declaration works for every input. The caller supplies
the argument, including any conversion, at each use of the slot. -/
def pass (j : IntKind) : Body j j (fun z : Int => z) (convertInt j) :=
  argument (ks := [j]) (fun z => singleton j z) 0

theorem passReady (j : IntKind) :
    (pass j).scalar.Prepared (CExpr.constantLimits (parameterTypes [j])).forReturn :=
  prepareScalarConstant _

def prior :=
  ((base 26 1).addFunction (definition (pass .u8) (passReady .u8))).addFunction
    (definition (pass .s64) (passReady .s64))

theorem installed : prior.ScalarRegistry :=
  (((base 26 1).prepareExpressions entryBody).registry.appendScalar
    (pass .u8).scalar (passReady .u8)).appendScalar (pass .s64).scalar (passReady .s64)

abbrev limits (work cells cap : Nat) :=
  ((ScopedDraft.empty ((programFuncs prior).map CFunc.signature)).requiring
    (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ cells)).limiting
      (installed.spec.prices leafCounts 0) countLaw ⟨cap⟩

/-- Typed lookup fixes both the result and all charges. Each new frame
starts after the previous argument has finished executing. -/
def sum (work cells cap : Nat) :=
  let ctx := limits work cells cap
  let arg := CExpr.ComputesScalar.pure (I := Unit) (ctx := ctx) (.literal .s32 293)
  let test := applyAt (p := prior) arg 1 (pass .u8).scalar (passReady .u8) arg.result
  let seed := invokeAt (.base (body := entryBody)) prior ctx 0 .s32
    (fun _ : { _i : Unit // convertInt .u8 293 ≠ 0 } => ())
  let byte := applyAt (p := prior) seed 1 (pass .u8).scalar (passReady .u8) seed.result
  let wide := applyAt (p := prior) byte 2 (pass .s64).scalar (passReady .s64) byte.result
  let fallback := CExpr.ComputesScalar.pure (I := { _i : Unit // convertInt .u8 293 = 0 })
    (ctx := ctx) (.literal .s32 0)
  let left := tern test (convert .s32 wide) fallback rfl
  binary (z := fun _ => 74) (.ring .sumOp rfl) left (convert .s32 test)
    (fun _ => by change ringAt .sumOp .s32 37 37 = some 74; decide +kernel)

set_option maxHeartbeats 1200000 in
theorem ready : (sum 23 1 11).Prepared := (sum 23 1 11).prepare

theorem admission (work cells cap : Nat) :
    (sum work cells cap).Prepared ↔ 23 ≤ work ∧ 1 ≤ cells ∧ 11 ≤ cap := by
  refine ⟨fun h => ⟨(h.resources.accepted.2.2 0).1,(h.resources.accepted.2.2 0).2,
    h.resources.additional.2.2⟩,fun ⟨w,m,c⟩ => ?_⟩
  exact (sum work cells cap).prepare (resources := .derive
    ⟨⟨trivial,fun _ => ⟨Nat.le_trans (by decide : 22 ≤ 23) w,m⟩⟩,trivial,fun _ => ⟨w,m⟩⟩
    ⟨⟨trivial,Nat.le_trans (by decide : 10 ≤ 11) c⟩,trivial,c⟩)

def entry := CFunc.withComputed _ ready
def program := prior.addEntry entry
theorem checked : program.ScalarRegistry := installed.appendComputed _ ready

theorem selected (n : Nat) :
    (sum 23 1 11).pathCost () n = CExpr.Usage.exactCost 22 1 := by
  have seed : entryBody.pathCost (entryBody.bindings ()) n = CExpr.Usage.exactCost 0 0 := rfl
  have literal {scope : List Type} (i : Int) (fit : InRange .s32 i) :
      (ScalarTerm.integer (ds := []) (IntegerTerm.literal (Γ := ScopedDraft scope) .s32 i fit)).expr.usage n =
        CExpr.Usage.exactCost 0 0 := rfl
  have nonzero : convertInt .u8 293 ≠ 0 := by decide +kernel
  simp only [sum,applyAt,← Fin.zero_eta,List.ofFn_succ,List.ofFn_zero,List.foldr_cons,List.foldr_nil,
    invokeAt,pathCost,CExpr.ComputesScalar.result,CheckedInteger.literal,CheckedInteger.scalar,CheckedInteger.inFrame,
    dite_eq_right nonzero,seed,literal,CExpr.Usage.unit,CExpr.Usage.seq_exact]
  rfl

theorem costs (n : Nat) :
    entry.calls.map CallSite.slot = [1,2,1,0,1] ∧ entry.nested = [1,0] ∧
    programWorstTime program n = 23 ∧ programWorstMem program n = 1 ∧
    (entry.price .computed 0 leafCounts).val = 11 ∧ entry.usage n 23 1 := by
  refine ⟨rfl,rfl,rfl,rfl,rfl,?_⟩
  apply ready.usage_of_path () (work := 22)
  rw [selected]
  exact ⟨rfl,rfl⟩

/-- The previous entry is now an operand. The branch can skip its
entire frame history, including nested calls. -/
def gated (enabled : Bool) :=
  let ctx := ScopedDraft.empty ((programFuncs program).map CFunc.signature)
  let left := CExpr.ComputesScalar.pure (I := Unit) (ctx := ctx)
    (.literal .s32 (if enabled then 1 else 0) (by cases enabled <;> decide))
  land left (ready.invoke program ctx 3 (fun _ => ()))

theorem gateReady (enabled : Bool) : (gated enabled).Prepared := (gated enabled).prepare

def gatedEntry (enabled : Bool) := CFunc.withComputed _ (gateReady enabled)
def gatedProgram (enabled : Bool) := program.addEntry (gatedEntry enabled)

theorem gateChecked (enabled : Bool) : (gatedProgram enabled).ScalarRegistry :=
  checked.appendComputed _ (gateReady enabled)

theorem gate_usage (n : Nat) :
    (gatedEntry false).usage n 2 0 ∧ (gatedEntry true).usage n 26 1 ∧
    programWorstTime (gatedProgram true) n = 26 ∧ programWorstMem (gatedProgram true) n = 1 := by
  refine ⟨?_,?_,rfl,rfl⟩
  · apply (gateReady false).usage_of_path () (work := 1)
    exact ⟨0,0,1,0,⟨rfl,rfl⟩,⟨rfl,rfl⟩,rfl,rfl⟩
  · apply (gateReady true).usage_of_path () (work := 25)
    let sub := (sum 23 1 11).pathCost () n
    change (((CExpr.Usage.exactCost 0 0).seq ((sub.seq .unit).seq .unit)).seq .unit) 25 1
    simp only [sub,selected n,CExpr.Usage.unit,CExpr.Usage.seq_exact]
    exact ⟨rfl,rfl⟩

end Frames

namespace Ordered
open LeanC.Clight.IntegerModel CExpr.ComputesScalar

def prior := helpers 29 2

theorem installed : prior.ScalarRegistry :=
  (helper_iff _ _).mpr ⟨by decide,by decide⟩

abbrev limits (work cells cap : Nat) :=
  ((ScopedDraft.empty ((programFuncs prior).map CFunc.signature)).requiring
    (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ cells)).limiting
      (installed.spec.prices leafCounts 0) countLaw ⟨cap⟩

/-- Slot 0 returns 37. Moving the U64 literal between the two positions
changes its conversion. The second function ignores its second formal,
but that operand must still execute and be charged. -/
def inner (work cells cap : Nat) (flip : Bool) (j : Fin Kinds.length) :
    Actual (limits work cells cap) Unit (Kinds.get j) :=
  let ctx := limits work cells cap
  let seed := invokeAt (.base (body := entryBody)) prior ctx 0 .s32 (fun _ : Unit => ())
  let big := CExpr.ComputesScalar.pure (I := Unit) (ctx := ctx) (.literal .u64 300)
  match j with
  | ⟨0,_⟩ => if flip then asArgument .u8 big else asArgument .u8 seed
  | ⟨1,_⟩ => if flip then asArgument .u16 seed else asArgument .u16 big

def outer (work cells cap : Nat) (j : Fin Kinds.length) :
    Actual (limits work cells cap) Unit (Kinds.get j) :=
  match j with
  | ⟨0,_⟩ =>
    let args := inner work cells cap false
    asArgument .u8 (applyArgsAt (p := prior) 2 IntegerSum.body.scalar IntegerSum.ready args (operands args))
  | ⟨1,_⟩ =>
    let args := inner work cells cap true
    asArgument .u16 (applyArgsAt (p := prior) 3 first.scalar firstReady args (operands args))

def tree (work cells cap : Nat) :=
  applyArgsAt (p := prior) 2 IntegerSum.body.scalar IntegerSum.ready (outer work cells cap)
    (operands (outer work cells cap))

set_option maxHeartbeats 1600000 in
theorem ready : (tree 29 2 11).Prepared := (tree 29 2 11).prepare

set_option maxHeartbeats 1600000 in
theorem admission (work cells cap : Nat) :
    (tree work cells cap).Prepared ↔ 29 ≤ work ∧ 2 ≤ cells ∧ 11 ≤ cap := by
  refine ⟨fun h => ⟨(h.resources.accepted.2.2 0).1,(h.resources.accepted.2.2 0).2,
    h.resources.additional.2.2⟩,fun ⟨w,m,c⟩ => ?_⟩
  exact (tree work cells cap).prepare (resources := .derive
    ⟨⟨trivial,fun _ => ⟨Nat.le_trans (by decide : 28 ≤ 29) w,m⟩⟩,trivial,fun _ => ⟨w,m⟩⟩
    ⟨⟨trivial,Nat.le_trans (by decide : 10 ≤ 11) c⟩,trivial,c⟩)

def entry := CFunc.withComputed _ ready
def program := prior.addEntry entry
theorem checked : program.ScalarRegistry := installed.appendComputed _ ready

theorem costs (n : Nat) :
    (tree 29 2 11).result () = (125 : Int) ∧ entry.calls.map CallSite.slot = [2,2,0,3,0] ∧
    entry.nested = [2,0,3,0] ∧ programWorstTime program n = 29 ∧ programWorstMem program n = 2 ∧
    (entry.price .computed 0 leafCounts).val = 11 := by
  exact ⟨rfl,rfl,rfl,rfl,rfl,rfl⟩

end Ordered

namespace Floating
open CExpr.ComputesScalar LeanC.Clight.IntegerModel LeanC.Clight.FloatModel

def baseProgram := (base 44 1).addFunction (scalarDefinition returning return_ready)

theorem baseReady : baseProgram.ScalarRegistry :=
  ((base 44 1).prepareExpressions entryBody).registry.appendScalar returning return_ready

abbrev budget (p : CProgram.{0}) (h : p.ScalarRegistry) (work cells cap : Nat) :=
  ((ScopedDraft.empty ((programFuncs p).map CFunc.signature)).requiring
    (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ cells)).limiting
      (h.spec.prices leafCounts 0) countLaw ⟨cap⟩

/-- The argument is the return of slot 0. Slot 1 computes the parity
expression in binary64. The new helper returns its negation in binary32. -/
def helper :=
  let ctx := budget baseProgram baseReady 19 1 5
  let seed := invokeAt (.base (body := entryBody)) baseProgram ctx 0 .s32 (fun _ : Unit => ())
  let wide := applyAt (p := baseProgram) seed 1 returning return_ready (fun _ => ⟨37,by decide⟩)
  floatCast .binary32 wide.floatNeg

theorem helperReady : helper.Prepared := helper.prepare

def prior := baseProgram.addFunction (.withComputed helper helperReady)
theorem installed : prior.ScalarRegistry := baseReady.keepEntry (baseReady.appendComputed _ helperReady)

/-- Both uses of the stored helper execute. Their results are consumed
by the existing checked float conversion and logical negation rules. -/
def tree (work cells cap : Nat) :=
  let ctx := budget prior installed work cells cap
  let v := helperReady.invoke prior ctx 2 (fun _ : Unit => ())
  let z := v.toIntegerExact .s32 (fun _ => -1) (by intro; rfl) (by intro; decide)
  binary (z := fun _ => -1) (.ring .sumOp rfl) z v.floatNot
    (fun _ => by change ringAt .sumOp .s32 (-1) 0 = some (-1); decide +kernel)

theorem ready : (tree 44 1 13).Prepared := (tree 44 1 13).prepare

theorem admission (work cells cap : Nat) :
    (tree work cells cap).Prepared ↔ 44 ≤ work ∧ 1 ≤ cells ∧ 13 ≤ cap := by
  refine ⟨fun h => ⟨(h.resources.accepted.2.2 0).1,(h.resources.accepted.2.2 0).2,
    h.resources.additional.2.2⟩,fun ⟨w,m,c⟩ => ?_⟩
  exact (tree work cells cap).prepare (resources := .derive
    ⟨⟨trivial,fun _ => ⟨Nat.le_trans (by decide : 43 ≤ 44) w,m⟩⟩,trivial,fun _ => ⟨w,m⟩⟩
    ⟨⟨trivial,Nat.le_trans (by decide : 12 ≤ 13) c⟩,trivial,c⟩)

def entry := CFunc.withComputed _ ready
def program := prior.addEntry entry
theorem checked : program.ScalarRegistry := installed.appendComputed _ ready

theorem costs (n : Nat) :
    prior.main = 0 ∧ program.main = 3 ∧ entry.calls.map CallSite.slot = [2,2] ∧
    programWorstTime program n = 44 ∧ programWorstMem program n = 1 ∧
    (entry.price .computed 0 leafCounts).val = 13 := ⟨rfl,rfl,rfl,rfl,rfl,rfl⟩

/-- The helper returns the infinity bit pattern unchanged. It has no
parameters. A call is defined even though a subsequent cast may fail. -/
def infinite : ScalarBodyFor [] (.floating .binary64)
    (fun _ : Unit => fun j => Fin.elim0 j) (fun _ => .bitPattern 0x7ff0000000000000) :=
  (FloatLiteral.mk (fmt := .binary64) 0x7ff0000000000000).checked.scalar

theorem infiniteReady : infinite.Prepared (CExpr.constantLimits (parameterTypes [])).forReturn :=
  prepareScalarConstant infinite

def withInfinity := baseProgram.addFunction (scalarDefinition infinite infiniteReady)
theorem infinityInstalled : withInfinity.ScalarRegistry := baseReady.appendScalar infinite infiniteReady

abbrev edgeLimits := budget withInfinity infinityInstalled 5 0 3

def exceptional (A : Type) :=
  applyArgsAt (p := withInfinity) (I := A) (caller := edgeLimits) 2 infinite infiniteReady
    (fun j => Fin.elim0 j) (fun _ => ()) (by intro; funext j; exact Fin.elim0 j)

theorem noInteger (dst : IntKind) :
    ¬ ∃ z : Unit → Int, ∀ i, floatToInt .binary64 dst ((exceptional Unit).result i) = some (z i) := by
  rintro ⟨z,ok⟩
  have eq := ok ()
  change none = some (z ()) at eq
  contradiction

/-- The false edge has no inputs. Only that fact permits the conversion
in the unselected arm. The uniform source bound still includes the call. -/
def guarded :=
  let test := CExpr.ComputesScalar.pure (I := Unit) (ctx := edgeLimits) (.literal .s32 1)
  let yes := CExpr.ComputesScalar.pure (I := { _i : Unit // (1 : Int) ≠ 0 }) (ctx := edgeLimits)
    (.literal .s32 7)
  let no := (exceptional { _i : Unit // (1 : Int) = 0 }).toInteger .s32
    (fun i => False.elim ((by decide : (1 : Int) ≠ 0) i.property))
  tern test yes no rfl

theorem guardedReady : guarded.Prepared := guarded.prepare
def guardedProgram := withInfinity.addEntry (.withComputed _ guardedReady)
theorem guardedChecked : guardedProgram.ScalarRegistry := infinityInstalled.appendComputed _ guardedReady

namespace Pairs

/-- The two operands return different precisions. At 2^25 the preceding
binary32 value is two units away, so doing the sum in binary32 would
erase the decrement in the subsequent comparison. -/
def large : ScalarBodyFor [] (.floating .binary64)
    (fun _ : Unit => fun j => Fin.elim0 j) (fun _ => .bitPattern 0x4180000000000000) :=
  (FloatLiteral.mk (fmt := .binary64) 0x4180000000000000).checked.scalar

theorem largeReady : large.Prepared (CExpr.constantLimits (parameterTypes [])).forReturn :=
  prepareScalarConstant large

def registry := prior.addFunction (scalarDefinition large largeReady)
theorem registered : registry.ScalarRegistry := installed.appendScalar large largeReady

def high (work cells cap : Nat) :=
  applyArgsAt (p := registry) (I := Unit) (caller := budget registry registered work cells cap)
    3 large largeReady (fun j => Fin.elim0 j) (fun _ => ()) (by intro; funext j; exact Fin.elim0 j)

def sum (work cells cap : Nat) :=
  let v := helperReady.invoke registry (budget registry registered work cells cap) 2 (fun _ : Unit => ())
  floatArithmetic .sumOp v (high work cells cap)

def less (work cells cap : Nat) :=
  floatCompare .lessThan (sum work cells cap) (high work cells cap)

theorem precision :
    (sum 31 1 11).result () = .bitPattern 0x417ffffff0000000 ∧
    (less 31 1 11).result () = (1 : Int) := ⟨rfl,rfl⟩

set_option maxHeartbeats 800000 in
theorem ready : (less 31 1 11).Prepared := (less 31 1 11).prepare

set_option maxHeartbeats 800000 in
theorem admission (work cells cap : Nat) :
    (less work cells cap).Prepared ↔ 31 ≤ work ∧ 1 ≤ cells ∧ 11 ≤ cap := by
  refine ⟨fun h => ⟨(h.resources.accepted.2.2 0).1,(h.resources.accepted.2.2 0).2,
    h.resources.additional.2.2⟩,fun ⟨w,m,c⟩ => ?_⟩
  exact (less work cells cap).prepare (resources := .derive
    ⟨⟨trivial,fun _ => ⟨Nat.le_trans (by decide : 30 ≤ 31) w,m⟩⟩,trivial,fun _ => ⟨w,m⟩⟩
    ⟨⟨trivial,Nat.le_trans (by decide : 10 ≤ 11) c⟩,trivial,c⟩)

def program := registry.addEntry (.withComputed _ ready)
theorem checked : program.ScalarRegistry := registered.appendComputed _ ready

/-- Both occurrences of the same quotient must execute. The x86-64
result is a quiet NaN, unordered even with itself. -/
def quotient :=
  let inf := applyArgsAt (p := withInfinity) (I := Unit)
    (caller := budget withInfinity infinityInstalled 18 0 9)
    2 infinite infiniteReady (fun j => Fin.elim0 j) (fun _ => ()) (by intro; funext j; exact Fin.elim0 j)
  floatDivide inf inf

def unordered := floatCompare .differentFrom quotient quotient

theorem nan :
    quotient.result () = .bitPattern 0xfff8000000000000 ∧ unordered.result () = (1 : Int) := ⟨rfl,rfl⟩

theorem nanNotInteger (dst : IntKind) : floatToInt .binary64 dst (quotient.result ()) = none := rfl

theorem nanReady : unordered.Prepared := unordered.prepare

def nanProgram := withInfinity.addEntry (.withComputed _ nanReady)
theorem nanChecked : nanProgram.ScalarRegistry := infinityInstalled.appendComputed _ nanReady

end Pairs

namespace Direct

def prior := base 12 0
theorem installed : prior.ScalarRegistry := (prior.prepareExpressions entryBody).registry
abbrev limits (work cap : Nat) := budget prior installed work 0 cap

def half (work cap : Nat) :=
  CExpr.ComputesScalar.literal (I := Unit) (ctx := limits work cap) (fmt := .binary32) ⟨0x3f000000⟩

def compareHalf (work cap : Nat) :=
  let one := CExpr.ComputesScalar.literal (I := Unit) (ctx := limits work cap)
    (fmt := .binary64) ⟨0x3ff0000000000000⟩
  floatCompare .lessThan (half work cap) one

/-- The right operand multiplies an integer result by one half.
The left operand is an integer produced by comparing floating literals. -/
def combine {work cap : Nat} {e}
    (arg : CExpr.ComputesInt (limits work cap) .s32 (fun _ : Unit => 37) e) :=
  let product := floatArithmetic .productOp (half work cap) (toFloat .binary64 arg)
  let whole := product.toIntegerExact .s32 (fun _ => 18) (by intro; rfl) (by intro; decide)
  binary (z := fun _ => 19) (.ring .sumOp rfl) (compareHalf work cap) whole
    (fun _ => by change ringAt .sumOp .s32 1 18 = some 19; decide +kernel)

def seed (work cap : Nat) :=
  invokeAt (.base (body := entryBody)) prior (limits work cap) 0 .s32 (fun _ : Unit => ())

def calling (work cap : Nat) :=
  combine (work := work) (cap := cap) (seed work cap)

def direct (work cap : Nat) :=
  combine (work := work) (cap := cap) (.pure (.literal .s32 37))

theorem callingReady : (calling 12 3).Prepared := (calling 12 3).prepare
theorem directReady : (direct 10 1).Prepared := (direct 10 1).prepare

theorem calling_iff (work cap : Nat) :
    (calling work cap).Prepared ↔ 12 ≤ work ∧ 3 ≤ cap := by
  refine ⟨fun h => ⟨(h.resources.accepted.2.2 0).1,h.resources.additional.2.2⟩,fun ⟨w,c⟩ => ?_⟩
  exact (calling work cap).prepare (resources := .derive
    ⟨⟨trivial,fun _ => ⟨Nat.le_trans (by decide : 11 ≤ 12) w,Nat.le_refl _⟩⟩,
      trivial,fun _ => ⟨w,Nat.le_refl _⟩⟩
    ⟨⟨trivial,Nat.le_trans (by decide : 2 ≤ 3) c⟩,trivial,c⟩)

theorem direct_iff (work cap : Nat) :
    (direct work cap).Prepared ↔ 10 ≤ work ∧ 1 ≤ cap := by
  refine ⟨fun h => ⟨(h.resources.accepted.2.2 0).1,h.resources.additional.2.2⟩,fun ⟨w,c⟩ => ?_⟩
  exact (direct work cap).prepare (resources := .derive
    ⟨⟨trivial,fun _ => ⟨Nat.le_trans (by decide : 9 ≤ 10) w,Nat.le_refl _⟩⟩,
      trivial,fun _ => ⟨w,Nat.le_refl _⟩⟩
    ⟨⟨trivial,Nat.zero_le _⟩,trivial,c⟩)

def callingProgram := prior.addEntry (.withComputed _ callingReady)
def directProgram := prior.addEntry (.withComputed _ directReady)
theorem callingChecked : callingProgram.ScalarRegistry := installed.appendComputed _ callingReady
theorem directChecked : directProgram.ScalarRegistry := installed.appendComputed _ directReady

end Direct

namespace Mixed

def start := (base 42 4).addFunction (scalarDefinition returning return_ready)
theorem startReady : start.ScalarRegistry :=
  ((base 42 4).prepareExpressions entryBody).registry.appendScalar returning return_ready

def before := start.addFunction (.withComputed helper helperReady)
theorem beforeReady : before.ScalarRegistry :=
  startReady.keepEntry (startReady.appendComputed _ helperReady)

def registry := before.addFunction (.withParameters MixedFrame.body MixedFrame.ready)
theorem registered : registry.ScalarRegistry :=
  beforeReady.appendParameters MixedFrame.body MixedFrame.ready

abbrev limits (work cells cap : Nat) := budget registry registered work cells cap

def seed (work cells cap : Nat) :=
  invokeAt (.base (body := entryBody)) registry (limits work cells cap) 0 .s32 (fun _ : Unit => ())

/-- The binary32 input is a computed helper result. The byte, the
binary64 bound and the unused U16 each make their own call to slot 0. -/
def args (work cells cap : Nat) :
    (j : Fin MixedFrame.decls.length) → ScalarActual (limits work cells cap) Unit (MixedFrame.decls.get j)
  | ⟨0,_⟩ => (helperReady.invoke registry (limits work cells cap) 2 (fun _ : Unit => ())).argument
  | ⟨1,_⟩ => (convert .u8 (seed work cells cap)).argument
  | ⟨2,_⟩ => (toFloat .binary64 (seed work cells cap)).argument
  | ⟨3,_⟩ => (convert .u16 (seed work cells cap)).argument

def comparison (work cells cap : Nat) :=
  applyTupleAt (p := registry) (caller := limits work cells cap)
    3 MixedFrame.body MixedFrame.ready (args work cells cap)

theorem values :
    scalarOperands (ds := MixedFrame.decls) (args 42 4 15) () =
      MixedFrame.tuple 0xbf800000 37 0x4042800000000000 37 ∧
    (comparison 42 4 15).result () = (1 : Int) := by
  refine ⟨?_,rfl⟩
  funext j
  match j with
  | ⟨0,_⟩ | ⟨1,_⟩ | ⟨2,_⟩ | ⟨3,_⟩ => rfl

set_option maxHeartbeats 800000 in
theorem ready : (comparison 42 4 15).Prepared := (comparison 42 4 15).prepare

set_option maxHeartbeats 800000 in
theorem admission (work cells cap : Nat) :
    (comparison work cells cap).Prepared ↔ 42 ≤ work ∧ 4 ≤ cells ∧ 15 ≤ cap := by
  refine ⟨fun h => ⟨(h.resources.accepted.2.2 0).1,(h.resources.accepted.2.2 0).2,
    h.resources.additional.2.2⟩,fun ⟨w,m,c⟩ => ?_⟩
  exact (comparison work cells cap).prepare (resources := .derive
    ⟨⟨trivial,fun _ => ⟨Nat.le_trans (by decide : 41 ≤ 42) w,m⟩⟩,trivial,fun _ => ⟨w,m⟩⟩
    ⟨⟨trivial,Nat.le_trans (by decide : 14 ≤ 15) c⟩,trivial,c⟩)

def entry := CFunc.withComputed _ ready
def program := registry.addEntry entry
theorem checked : program.ScalarRegistry := registered.appendComputed _ ready

theorem costs (n : Nat) :
    registry.main = 0 ∧ program.main = 4 ∧ programWorstTime program n = 42 ∧
    programWorstMem program n = 4 ∧ (entry.price .computed 0 leafCounts).val = 15 :=
  ⟨rfl,rfl,rfl,rfl,rfl⟩

end Mixed

end Floating

end Examples.NativeScalar.Registry
