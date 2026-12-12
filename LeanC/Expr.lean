import LeanC.Types
import LeanC.TypeClasses
import LeanC.Arrays
import LeanC.Context
import LeanC.Literals
import LeanC.Variables
import LeanC.Ops

/-!
# Expression syntax and emission

`CExpr Γ α` records a result type and construction evidence. The built-in
operator instances describe the draft DSL rules. Agreement with C integer
promotions, defined evaluation and emission belongs to the expression
verification milestone in `doc/expression_hardening.md`.

The static index constructor checks a bound at a constant index. The
computed form retains its integer operand. Its certified use requires
bounds on that operand for every input in the declared domain. The
variable constructor requires the declared type at its actual binding index.
A field projection requires the selected slot in the aggregate schema to have its result type.
Expression result types live in `Type 0`.

`CExpr.call` stores argument strings and caller-supplied cost functions.
`mkCallWithRaw` checks first-order raw syntax and computes its argument
costs before rendering it. Program traversal sees the outer call node.
`CExpr.invoke` retains the nonvariadic prototype and every converted
argument tree. Native certification derives its bounds from executions.
-/

namespace LeanC
universe v

/-- Type-0 constant index for `within_bounds` proofs (see module doc).
`CConstIndex` cannot be used here (universe `Type (u+1)` vs `Type 0`). -/
inductive CNatIndex (v : Nat) : Type where
| mk
instance {v : Nat} : CIndex (CNatIndex v) where
  isIndex := True
  value := v

/-- Each constructor determines both the source and destination of a permitted cast.
The U8/I32 promotion and narrowing witnesses have Clight semantics in the checked scalar API. -/
inductive ValidCast : (α β : Type) → Type where
| integer {src : CIntSize} {signed : Bool} (dst : CIntSize) (dstSigned : Bool) :
    ValidCast (CIntType src signed) (CIntType dst dstSigned)
| charToInt (dst : CIntSize) (signed : Bool) : ValidCast (CCharType Unit) (CIntType dst signed)
| floatFormat (src dst : BinaryFloatFormat) : ValidCast (CFloatType src.size) (CFloatType dst.size)
| floatToInteger (fmt : BinaryFloatFormat) (sz : CIntSize) (signed : Bool) :
    ValidCast (CFloatType fmt.size) (CIntType sz signed)
| integerToFloat {sz : CIntSize} {signed : Bool} (fmt : BinaryFloatFormat) :
    ValidCast (CIntType sz signed) (CFloatType fmt.size)
| charToFloat (fmt : BinaryFloatFormat) : ValidCast (CCharType Unit) (CFloatType fmt.size)
/-- Explicit scalar lvalue conversions let a volatile access supply the
unqualified value to its consumer. -/
| readInteger (sz : CIntSize) (signed : Bool) :
    ValidCast (CTypeQualificationVolatile (CIntType sz signed)) (CIntType sz signed)
| readChar : ValidCast (CTypeQualificationVolatile (CCharType Unit)) (CCharType Unit)
| readFloat (fmt : BinaryFloatFormat) :
    ValidCast (CTypeQualificationVolatile (CFloatType fmt.size)) (CFloatType fmt.size)
| promoteU8 : ValidCast CUInt8Type CInt32Type
| narrowU8 : ValidCast CInt32Type CUInt8Type
| widen8_16 : ValidCast (CIntType .I8 true) (CIntType .I16 true)
| widen16_32 : ValidCast (CIntType .I16 true) (CIntType .I32 true)
| widen32_64 : ValidCast (CIntType .I32 true) (CIntType .I64 true)
| toUnsigned32 : ValidCast (CIntType .I32 true) (CIntType .I32 false)
| toFloat32 : ValidCast (CIntType .I32 true) (CFloatType .F32)

/-- The target type is determined by the cast witness. -/
def ValidCast.targetName {α β} : ValidCast α β → String
  | .integer sz s | .charToInt sz s | .floatToInteger _ sz s => sz.cName s
  | .readInteger sz s => sz.cName s
  | .readChar => "unsigned char"
  | .readFloat .binary32 => "float"
  | .readFloat .binary64 => "double"
  | .promoteU8 => "int32_t"
  | .narrowU8 => "uint8_t"
  | .widen8_16 => "int16_t"
  | .widen16_32 => "int32_t"
  | .widen32_64 => "int64_t"
  | .toUnsigned32 => "uint32_t"
  | .floatFormat _ .binary32 | .toFloat32 | .integerToFloat .binary32 | .charToFloat .binary32 => "float"
  | .floatFormat _ .binary64 | .integerToFloat .binary64 | .charToFloat .binary64 => "double"

/-- Field lookup in the aggregate declaration used by an expression. -/
class CFieldTypes (S : Type) where
  fieldType : Nat → Option Type

instance (fields : List Type) (tag : Option Nat) : CFieldTypes (CStructType fields tag) where
  fieldType i := fields[i]?
instance (fields : List Type) (tag : Option Nat) : CFieldTypes (CUnionType fields tag) where
  fieldType i := fields[i]?

class HasStructField (S : Type) (idx : Nat) (α : Type) [CFieldTypes S] : Prop where
  declared : CFieldTypes.fieldType S idx = some α

/-- A field access keeps the declaration used for lookup. A named bit-field
has the integer result type that CompCert derives from its width and carrier. -/
class inductive CFieldResult : Type → Type → Prop where
  | ordinary (α : Type) [IsCType α] : CFieldResult α α
  | bitfield {α : Type} (c : CBitfieldCarrier α) (n : Nat) (valid : c.widthOK n false = true) :
      CFieldResult (@CBitfield α c n false valid) (c.resultType n false)

attribute [instance] CFieldResult.ordinary

/-- Expression syntax indexed by its draft C result type. The equality
witnesses guide dependent elimination. The other premises use
`litFitsType`, operator signatures, `ValidCast`, scope, array and field
instances. Their definitions determine the strength of each check. -/
inductive CExpr (Γ : Type v) [CContext Γ] : (α : Type) → [IsCType α] → Type 1 where
| lit   {α : Type} [IsCType α] : (l : CLiteral α) → litFitsType l = true → CExpr Γ α
| var   {α : Type} [IsCType α] : CVarRef Γ α → CExpr Γ α
| unop  {Op In Out : Type} [IsCType In] [IsCType Out] [IsCUnOp Op] [UnOpSig Op In Out] :
    Op → CExpr Γ In → CExpr Γ Out
| binop {Op In Out : Type} [IsCType In] [IsCType Out] [IsCBinOp Op] [BinOpSig Op In Out] :
    Op → CExpr Γ In → CExpr Γ In → CExpr Γ Out
| shift {Op In Count Out : Type} [IsCType In] [IsCType Count] [IsCType Out]
    [IsIntegerType In] [IsIntegerType Count] [IsShiftBinOp Op] [BinOpSig Op In Out] :
    Op → CExpr Γ In → CExpr Γ Count → CExpr Γ Out
| cast  {α β : Type} [IsCType α] [IsCType β] :
    CExpr Γ α → ValidCast α β → CExpr Γ β
/-- Pointer addition counts elements. The certified path checks the live
extent at each addition, including intermediate one-past positions. -/
| ptrAdd {β γ : Type} {sz : CIntSize} {signed : Bool}
    [IsCType β] [IsPointedCType β] [IsCType γ] :
    CExpr Γ (CPointerType β) → CExpr Γ (CIntType sz signed) → γ = CPointerType β → CExpr Γ γ
/-- A dereference is typed by its pointer operand. Its safety depends
on the individual pointer and the current memory at evaluation. -/
| deref {β : Type} [IsCType β] [IsPointedCType β] :
    CExpr Γ (CPointerType β) → CExpr Γ β
| addr  {α β : Type} [IsCType α] [IsCType β] :
    CVarRef Γ α → β = CPointerType α → CExpr Γ β
| index {γ β : Type} {n : Nat} [IsCType γ] [IsCType β] [IsPointedCType β] :
    CExpr Γ γ → γ = CGlobalStaticMemoryBlock β n → Fin n → CExpr Γ β
| indexAt {γ β : Type} {n : Nat} {sz : CIntSize} {signed : Bool}
    [IsCType γ] [IsCType β] [IsPointedCType β] :
    CExpr Γ γ → γ = CGlobalStaticMemoryBlock β n → CExpr Γ (CIntType sz signed) → CExpr Γ β
| field {S α : Type} [IsCType S] [IsCType α] [CFieldTypes S] :
    CExpr Γ S → (idx : Nat) → (member : Type := α) → [HasStructField S idx member] →
    [CFieldResult member α] → CExpr Γ α
| tern  {α : Type} [IsCType α] {sz : CIntSize} {signed : Bool} :
    CExpr Γ (CIntType sz signed) → CExpr Γ α → CExpr Γ α → CExpr Γ α
/-- A nonvariadic prototype fixes the number and types of arguments.
Keep the embedded trees, including calls inside other calls. The native
constructor computes both the complete cost and the callee envelope. -/
| invoke {α : Type} [IsCType α] {ts : List Type} {params : CVarScope ts} :
    (fname : String) → CFunctionType params false α →
    ((i : Fin ts.length) → @CExpr Γ _ (ts.get i) (params.witnessAt i)) →
    (totalTime totalPeak declaredTime declaredMem : Nat → Nat) → CExpr Γ α
| call  {α : Type} [IsCType α] :
    (fname : String) → (argStrs : List String) →
    (argTime argMem declaredTime declaredMem : Nat → Nat) → CExpr Γ α

/-- Project an ordinary field using the member list of the original declaration. -/
def CStructType.field {ts : List Type} {tag : Option Nat} (_ : CStructType ts tag) {Γ : Type v} [CContext Γ]
    (base : CExpr Γ (CStructType ts tag)) (i : Nat) {α : Type} [IsCType α]
    (member : ts[i]? = some α := by rfl) : CExpr Γ α :=
  letI : HasStructField (CStructType ts tag) i α := ⟨member⟩
  .field base i

def CUnionType.field {ts : List Type} {tag : Option Nat} (_ : CUnionType ts tag) {Γ : Type v} [CContext Γ]
    (base : CExpr Γ (CUnionType ts tag)) (i : Nat) {α : Type} [IsCType α]
    (member : ts[i]? = some α := by rfl) : CExpr Γ α :=
  letI : HasStructField (CUnionType ts tag) i α := ⟨member⟩
  .field base i

/-- Project a named bit-field from a source aggregate using its original declaration. -/
def CExpr.bitfield {Γ : Type v} [CContext Γ] {S : Type} [IsCType S] [CFieldTypes S]
    (base : CExpr Γ S) (i : Nat) {α : Type} [c : CBitfieldCarrier α] {n : Nat}
    {valid : c.widthOK n false = true}
    (member : CFieldTypes.fieldType S i = some (CBitfield α n false valid)) :
    CExpr Γ (c.resultType n false) :=
  letI : HasStructField S i (CBitfield α n false valid) := ⟨member⟩
  letI := CFieldResult.bitfield c n valid
  .field base i (CBitfield α n false valid)

/-- Untyped argument syntax used by `mkCallWithRaw` to render arguments and
compute their modeled costs. Direct `CExpr.call` construction accepts the
rendered strings and functions independently. -/
inductive RawExpr where
| intLit (v : Int) : RawExpr
| strLit (s : String) : RawExpr
| var (idx : Nat) : RawExpr
| add (l r : RawExpr) : RawExpr
| callRaw (fname : String) (args : List RawExpr) : RawExpr

/-- Closed time bound of untyped syntax: `+1` per node, call adds
dispatch `+1` on top of summed args (callee body excluded — counted
via `declaredTime` at `CExpr.call`). -/
def rawTimeBound : RawExpr → Nat
| .intLit _ => 0
| .strLit _ => 1
| .var _ => 1
| .add l r => rawTimeBound l + rawTimeBound r + 1
| .callRaw _ args => (args.map rawTimeBound).sum + 1

/-- Closed memory bound of untyped syntax: high-water `max`
(`strLit` = UTF-8 byte extent including the terminator, others `0` except `add` max; `callRaw` maxes
over args — callee mem added at `CExpr` level via `declaredMem`,
so nested `puts(f(x))` keeps the inner high-water, not `0`). -/
def rawMemBound : RawExpr → Nat
| .intLit _ => 0
| .strLit s => stringExtent s
| .var _ => 0
| .add l r => Nat.max (rawMemBound l) (rawMemBound r)
| .callRaw _ args => (args.map rawMemBound).foldl (fun acc m => Nat.max acc m) 0

/-- Emit untyped syntax (proof-free, for `argStrs` construction). -/
def emitRaw : RawExpr → String
| .intLit v => toString v
| .strLit s => emitString s
| .var idx => s!"x{idx}"
| .add l r => s!"({emitRaw l} + {emitRaw r})"
| .callRaw f args => s!"{f}({String.intercalate ", " (args.map emitRaw)})"

/-- Summed arg costs for a `List RawExpr` (what `CExpr.call` stores
as `argTime/argMem`, lifted to cost functions — args are closed syntax
so the fn is const; `n`-variation enters via `declaredTime/Mem`). -/
def rawArgsTime (args : List RawExpr) : Nat :=
  (args.map rawTimeBound).sum

def rawArgsMem (args : List RawExpr) : Nat :=
  args.foldl (fun acc a => Nat.max acc (rawMemBound a)) 0

/-- Lifted arg-cost functions (N1): closed sums as `Nat → Nat`. -/
def rawArgsTimeFn (args : List RawExpr) : Nat → Nat :=
  fun _ => rawArgsTime args

def rawArgsMemFn (args : List RawExpr) : Nat → Nat :=
  fun _ => rawArgsMem args

/-- Collect the callee names in a raw argument tree for the first-order
check before the helper renders that tree. -/
def rawCallFnames : RawExpr → List String
  | .callRaw f args => f :: (args.flatMap rawCallFnames)
  | .add l r => rawCallFnames l ++ rawCallFnames r
  | _ => []

/-- First-order raw arguments contain no `callRaw` nodes. The list form
of this check is a premise of `mkCallWithRaw`. -/
def rawIsFirstOrder : RawExpr → Prop
  | r => rawCallFnames r = []

/-- List version: all args first-order (no nested `callRaw`). -/
def rawArgsFirstOrder (args : List RawExpr) : Prop :=
  args.flatMap rawCallFnames = []

/-- Checked `call` constructor: `argTime/argMem` by computation from
`args` (as const fns), `argStrs` by emission. P2 E2: takes
`(h : rawArgsFirstOrder args)` — nested lift fails to typecheck.
Only `declaredTime/declaredMem : Nat → Nat` remain as explicit assumptions
(discharged by `Program`). -/
def mkCallWithRaw {Γ : Type v} [CContext Γ] {α : Type} [IsCType α]
    (fname : String) (args : List RawExpr)
    (_h : rawArgsFirstOrder args)
    (declaredTime declaredMem : Nat → Nat) : CExpr Γ α :=
  CExpr.call fname (args.map emitRaw)
    (rawArgsTimeFn args) (rawArgsMemFn args) declaredTime declaredMem

/-- WHAT `emitExpr` produces: minimal C syntax for every ctor (proof args
are erased — they have no runtime content). Operators emit via their
`IsCUnOp`/`IsCBinOp` instances — no closed match on all ops. -/
def emitExpr {Γ : Type v} [CContext Γ] {α : Type} [IsCType α] :
    CExpr Γ α → String
| .lit l _ => emitLit l
| .var ref => s!"x{ref.toNat}"
| @CExpr.unop _ _ Op In _ _ _ _ _ op e =>
    s!"({emitUnOp (Op := Op) op}({emitExpr (α := In) e}))"
| @CExpr.binop _ _ Op In _ _ _ _ _ op l r =>
    s!"({emitExpr (α := In) l} {emitBinOp (Op := Op) op} {emitExpr (α := In) r})"
| @CExpr.shift _ _ Op In Count _ _ _ _ _ _ _ _ op l r =>
    s!"({emitExpr (α := In) l} {emitBinOp (Op := Op) op} {emitExpr (α := Count) r})"
| @CExpr.cast _ _ _ _ _ _ e cast => s!"(({cast.targetName})({emitExpr e}))"
| @CExpr.ptrAdd _ _ _ _ _ _ _ _ _ base i _ => s!"({emitExpr base} + {emitExpr i})"
| @CExpr.deref _ _ _ _ _ e => s!"(*{emitExpr e})"
| @CExpr.addr _ _ _ _ _ _ v _ => s!"&x{v.toNat}"
| @CExpr.index _ _ _ _ _ _ _ _ base _ i => s!"({emitExpr base})[{i.val}]"
| @CExpr.indexAt _ _ _ _ _ _ _ _ _ _ base _ i => s!"({emitExpr base})[{emitExpr i}]"
| @CExpr.field _ _ _ _ _ _ _ base idx _ _ _ => s!"{emitExpr base}.f{idx}"
| .tern g t e => s!"({emitExpr g} ? {emitExpr t} : {emitExpr e})"
| @CExpr.invoke _ _ _ _ ts params fname _ args _ _ _ _ =>
    let actuals := List.ofFn fun i => @emitExpr Γ _ (ts.get i) (params.witnessAt i) (args i)
    s!"{fname}({String.intercalate ", " actuals})"
| .call fname argStrs _ _ _ _ => s!"{fname}({String.intercalate ", " argStrs})"

/-- Same-type addition requires a signature whose result really is the input type. -/
theorem add_preserves_type {Γ : Type v} [CContext Γ]
    {α : Type} [IsCType α] [BinOpSig CAddOp α α] (l r : CExpr Γ α) :
    ∃ (e : CExpr Γ α), e = CExpr.binop (Op := CAddOp) .add l r :=
  ⟨_, rfl⟩

example {Γ : Type v} [CContext Γ] (l r : CExpr Γ CUInt8Type) : CExpr Γ CInt32Type :=
  CExpr.binop CAddOp.add l r

example {Γ : Type v} [CContext Γ]
    (l r : CExpr Γ CUInt32Type) :
    CExpr Γ CUInt32Type :=
  CExpr.binop (Op := CAddOp) .add l r

example {Γ : Type v} [CContext Γ]
    (_ : CExpr Γ CUInt32Type) :
    IsIntegerNonnegative CUInt32Type :=
  inferInstance

/-- `lt` returns signed `I32`, never the operand type. -/
example {Γ : Type v} [CContext Γ]
    {α : Type} [IsCType α] [IsIntegerType α]
    (l r : CExpr Γ α) :
    CExpr Γ (CIntType .I32 true) :=
  CExpr.binop (Op := CLtOp) .lt l r

/-- `&&` returns signed `I32` as well. -/
example {Γ : Type v} [CContext Γ]
    {α : Type} [IsCType α] [IsIntegerType α]
    (l r : CExpr Γ α) :
    CExpr Γ (CIntType .I32 true) :=
  CExpr.binop (Op := CLandOp) .land l r

/-- `!x` returns signed `I32`. -/
example {Γ : Type v} [CContext Γ]
    {α : Type} [IsCType α] [IsIntegerType α]
    (e : CExpr Γ α) :
    CExpr Γ (CIntType .I32 true) :=
  CExpr.unop (Op := CNotOp) .not e

/-- Unary minus promotes a byte before negation. -/
example {Γ : Type v} [CContext Γ] (e : CExpr Γ CUInt8Type) : CExpr Γ CInt32Type :=
  CExpr.unop (Op := CNegOp) .neg e

end LeanC
