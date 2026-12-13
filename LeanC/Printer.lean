import LeanC.Func

/-! Identifier spelling, operator tokens and prototype C text live here. -/
namespace LeanC
universe v

def emitUnOp {Op : Type} [IsCUnOp Op] (op : Op) : String :=
  match unaryOperation op with
  | .neg => "-"
  | .not => "!"
  | .bnot => "~"

def emitBinOp {Op : Type} [IsCBinOp Op] (op : Op) : String :=
  match binaryOperation op with
  | .add => "+"
  | .sub => "-"
  | .mul => "*"
  | .div => "/"
  | .mod => "%"
  | .lt => "<"
  | .le => "<="
  | .eq => "=="
  | .ge => ">="
  | .gt => ">"
  | .ne => "!="
  | .and => "&"
  | .or => "|"
  | .xor => "^"
  | .shl => "<<"
  | .shr => ">>"
  | .land => "&&"
  | .lor => "||"

/-- Fixed-width octal escapes cannot consume a digit from the following byte. -/
private def stringByteChars (b : UInt8) : List Char :=
  let n := b.toNat
  if 32 ≤ n && n ≤ 126 && n != 34 && n != 92 && n != 63 then [Char.ofNat n]
  else ['\\', Char.ofNat (48 + n / 64), Char.ofNat (48 + n / 8 % 8), Char.ofNat (48 + n % 8)]

def emitString (s : String) : String := String.ofList ('"' :: s.toUTF8.data.toList.flatMap stringByteChars ++ ['"'])

def CIntSize.cName (sz : CIntSize) (signed : Bool) : String :=
  (if signed then "int" else "uint") ++
    (match sz with | .I8 => "8" | .I16 => "16" | .I32 => "32" | .I64 => "64") ++ "_t"

/-- Render validated integer values on targets with 32-bit int and the C99 exact-width types. -/
def emitInt (sz : CIntSize) (signed : Bool) (v : Int) : String :=
  match sz with
  | .I8 | .I16 => s!"(({sz.cName signed}){v})"
  | .I32 =>
    if signed then (if v == -2147483648 then "INT32_MIN" else toString v)
    else s!"{v}u"
  | .I64 =>
    if !signed then s!"UINT64_C({v})"
    else if v == -9223372036854775808 then "INT64_MIN"
    else if v < 0 then s!"(-INT64_C({v.natAbs}))"
    else s!"INT64_C({v})"

def emitLit {α} [IsCType α] : CLiteral α → String
| .intLit sz signed v _ => emitInt sz signed v
| .charLit v _ => "'" ++ toString (Char.ofNat v.toNat) ++ "'"
| .floatLit _ v _ => toString v
| .floatBits fmt bits _ =>
    let (size, ty) := match fmt with
      | .binary32 => (CIntSize.I32, "float") | .binary64 => (.I64, "double")
    let payload := emitInt size false bits.toNat
    "((union { " ++ size.cName false ++ " bits; " ++ ty ++ " value; }){ .bits = " ++ payload ++ " }).value"
| .strLit s _ => emitString s
| .tableLit sz signed _ elems _ =>
    "((" ++ sz.cName signed ++ "[]){" ++
      String.intercalate ", " (elems.toList.map (emitInt sz signed)) ++ "})"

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

/-- Only the printer turns a declaration position into text. -/
def emitFunctionId (slot : Nat) : String := s!"fn_{slot}"

/-- Render each typed operation and declaration position as C text. -/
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
| @CExpr.invoke _ _ _ _ ts params callee args _ _ =>
    let actuals := List.ofFn fun i => @emitExpr Γ _ (ts.get i) (params.witnessAt i) (args i)
    s!"{emitFunctionId callee.toNat}({String.intercalate ", " actuals})"

/-- The prototype printer cannot declare global tables or reproduce
the effects of a returning sequence. Reject those definitions here. -/
def CFunc.Printable : CFunc → Prop
  | @CFunc.withBody _ _ ts _ _ _ _ => ts = []
  | _ => False

def CFunc.bodySrc (f : CFunc) (proof : f.Printable) : String := by
  cases f with
  | @withBody _ _ _ _ _ body _ => exact emitExpr body ++ ";"
  | withSteps | measured | leaf => exact False.elim proof

/-- C sketch: `x{idx} = <rhs>;`. -/
def emitAssign {Γ : Type v} [CContext Γ] {α : Type} [IsCType α]
    (lhs : CVarRef Γ α) (rhs : CExpr Γ α) : String :=
  s!"x{lhs.toNat} = {emitExpr rhs};"

/-- C sketch: `T x{idx};` or `T x{idx} = <init>;` (type erased to `auto`
in the draft — full type printing is future work). -/
def emitDecl {Γ : Type v} [CContext Γ] {α : Type} [IsCType α]
    (lhs : CVarRef Γ α) : Option (CExpr Γ α) → String
| none => s!"auto x{lhs.toNat};"
| some init => s!"auto x{lhs.toNat} = {emitExpr init};"

/-- C sketch: `return <e>;`. -/
def emitReturn {Γ : Type v} [CContext Γ] {α : Type} [IsCType α]
    (e : CExpr Γ α) : String :=
  s!"return {emitExpr e};"

end LeanC
