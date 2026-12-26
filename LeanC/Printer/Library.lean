import LeanC.Native.ByteProbe
import LeanC.Native.StaticPool

/-! Restricted C11 syntax shared by the scan experiments and linked byte
libraries. The linked dialect uses a compound statement to delimit the
two parts of every sequence. A loop has a body and a separate increment
statement. Reject continue because it would skip this increment. -/
namespace LeanC.Printer.Library
open LeanC.Native LeanC.Native.Heap
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.AST (ident cc_default)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq (intOfZ posToNat)
open CompCert4Lean.Lib
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def castText (ty arg : String) := "((" ++ ty ++ ")" ++ arg ++ ")"
def binaryText (op a b : String) := "(" ++ a ++ " " ++ op ++ " " ++ b ++ ")"
def indent (depth : Nat) := String.ofList (List.replicate (2 * depth) ' ')

def spelling (ty : Ctypes.type) (ro : Bool) : Option String :=
  if ty = intType .s32 then some "int"
  else if ty = intType .u8 then some "unsigned char"
  else if ty = intType .u64 then some "size_t"
  else if ty = ptrType Copy.byte then some (if ro then "const unsigned char *" else "unsigned char *")
  else if ty = voidPtr then some "void *"
  else none

def operator (extended : Bool) (op : Cop.binary_operation) (ty : Ctypes.type) : Option String :=
  match op with
  | .Oadd => if ty = intType .u64 ∨ ty = ptrType Copy.byte then some "+" else none
  | .Olt => if ty = intType .s32 then some "<" else none
  | .Osub => if ty = intType .s32 ∨ (extended ∧ ty = intType .u64) then some "-" else none
  | .Oeq => if ty = intType .s32 then some "==" else none
  | .One => if extended ∧ ty = intType .s32 then some "!=" else none
  | _ => none

/-- One recursive printer for both the original read-only expression
domain and the larger linked domain. -/
def expression (extended : Bool) (readOnly : expr → Bool)
    (localName temp : ident → Option String) : expr → Option String
  | .Evar id _ => localName id
  | .Etempvar id _ => temp id
  | .Econst_long word ty => do
    guard (ty = intType .u64)
    return (intOfZ (Integers.Int64.unsigned word)).repr ++ "UL"
  | .Econst_int word ty => do
    guard (extended ∧ ty = intType .s32)
    let v := intOfZ (Integers.Int.unsigned word)
    guard (0 ≤ v ∧ v ≤ 2147483647)
    return v.repr
  | .Ederef p ty => do
    guard (ty = intType .u8)
    return "(*" ++ (← expression extended readOnly localName temp p) ++ ")"
  | .Ecast a ty => do
    return castText (← spelling ty (readOnly a)) (← expression extended readOnly localName temp a)
  | .Eunop .Onotbool a ty => do
    guard (extended ∧ ty = intType .s32)
    return "(!" ++ (← expression extended readOnly localName temp a) ++ ")"
  | .Ebinop op a b ty => do
    return binaryText (← operator extended op ty)
      (← expression extended readOnly localName temp a) (← expression extended readOnly localName temp b)
  | _ => none

def statements (linked : Bool) (symbol : ident → Option String)
    (render : expr → Option String) (temp : ident → Option String)
    (s : statement) (depth : Nat) : Option String :=
  match s with
  | .Sskip => some (if linked then indent depth ++ ";\n" else "")
  | .Sbreak => do
    guard linked
    return indent depth ++ "break;\n"
  | .Sassign lhs rhs => do
    guard linked
    return indent depth ++ (← render lhs) ++ " = " ++ (← render rhs) ++ ";\n"
  | .Sset slot rhs => do
    return indent depth ++ (← temp slot) ++ " = " ++ (← render rhs) ++ ";\n"
  | .Scall dst (.Evar id (.Tfunction _ _ cc)) args => do
    guard (linked ∧ cc = cc_default)
    let lhs ← match dst with
      | none => some ""
      | some i => (temp i).map (· ++ " = ")
    return indent depth ++ lhs ++ (← symbol id) ++ "(" ++
      String.intercalate ", " (← args.mapM render) ++ ");\n"
  | .Ssequence first second => do
    let d := if linked then depth+1 else depth
    let l ← statements linked symbol render temp first d
    let r ← statements linked symbol render temp second d
    return if linked then indent depth ++ "{\n" ++ l ++ r ++ indent depth ++ "}\n" else l ++ r
  | .Sifthenelse guard yes no => do
    return indent depth ++ "if (" ++ (← render guard) ++ ") {\n" ++
      (← statements linked symbol render temp yes (depth+1)) ++ indent depth ++ "} else {\n" ++
      (← statements linked symbol render temp no (depth+1)) ++ indent depth ++ "}\n"
  | .Sloop body iter => do
    return indent depth ++ "for (;;) {\n" ++ (← statements linked symbol render temp body (depth+1)) ++
      (← statements linked symbol render temp iter (depth+1)) ++ indent depth ++ "}\n"
  | .Sreturn none => some (indent depth ++ "return;\n")
  | .Sreturn (some result) => do
    return indent depth ++ "return " ++ (← render result) ++ ";\n"
  | _ => none

/-- The exterior names and const annotations are ABI information. The
printer obtains parameter, temporary and result types from Clight. -/
structure Interface where
  names : List (ident × String)
  readOnly : ident → Nat → Bool
  readOnlyTemp : ident → ident → Bool := fun _ _ => false

def memory : Interface where
  names := ["leanc_memcmp","leanc_memchr","leanc_memset","leanc_memcpy","leanc_memmove",
    "leanc_consume_record"].mapIdx fun i name => (Static.poolId 0 i,name)
  readOnly f j := (f == Static.poolId 0 0 && j < 2) ||
    (f == Static.poolId 0 1 && j == 0) ||
    ((f == Static.poolId 0 3 || f == Static.poolId 0 4) && j == 1)

  readOnlyTemp f i := (f == Static.poolId 0 3 || f == Static.poolId 0 4) && i == tempId 1

def localName (isTemp : Bool) (id : ident) : String :=
  (if isTemp then "t" else "p") ++ (posToNat id).repr

private def scopedName (scope : List (ident × Ctypes.type)) (t : Bool) (id : ident) : Option String :=
  (scope.lookup id).map fun _ => localName t id

def declaration (isTemp ro : Bool) (v : ident × Ctypes.type) : Option String := do
  let ty ← spelling v.2 ro
  let sep := match v.2 with | .Tpointer .. => "" | _ => " "
  let qual := if ro && v.2 == voidPtr then "const " else ""
  return qual ++ ty ++ sep ++ localName isTemp v.1

def signature (abi : Interface) (id : ident) (f : function) : Option String := do
  let name ← abi.names.lookup id
  guard (f.fn_callconv = cc_default ∧ f.fn_vars = [])
  let params ← (f.fn_params.mapIdx fun i v => declaration false (abi.readOnly id i) v).mapM (fun value => value)
  let ret ← spelling f.fn_return false
  let sep := match f.fn_return with | .Tpointer .. => "" | _ => " "
  return ret ++ sep ++ name ++ "(" ++ String.intercalate ", " params ++ ")"

def renderFunction (abi : Interface) (id : ident) (f : function) : Option String := do
  let head ← signature abi id f
  let isConst (p : ident) := (f.fn_params.mapIdx fun i arg =>
    (arg.1,abi.readOnly id i)).lookup p |>.getD false
  let locals ← f.fn_temps.mapM (fun v => do return "  " ++ (← declaration true (abi.readOnlyTemp id v.1) v) ++ ";\n")
  let ro : expr → Bool := fun a => match a with
    | .Evar p _ => isConst p
    | _ => false
  let tmp := scopedName f.fn_temps true
  let body ← statements true (fun fn => abi.names.lookup fn) (expression true ro (scopedName f.fn_params false) tmp)
    tmp f.fn_body 1
  return head ++ " {\n" ++ String.join locals ++ body ++ "}\n"

def preamble := "#include <stddef.h>\n\n"

/-- All definitions are public, in declaration order. The final
function is the library's designated symbol, with no hosted startup. -/
def renderWith (abi : Interface) (p : program) : Option String := do
  guard (p.prog_public = p.prog_defs.map Prod.fst ∧
    p.prog_public.getLast? = some p.prog_main ∧ p.prog_types = [])
  let bodies ← p.prog_defs.mapM (fun item => do
    let (key,.Gfun (.Internal f)) := item | none
    renderFunction abi key f)
  return preamble ++ String.intercalate "\n" bodies

def render := renderWith memory
end LeanC.Printer.Library
