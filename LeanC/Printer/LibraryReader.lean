import LeanC.Printer.Library

/-! Restricted C11 reader for fully parenthesized expressions, direct
calls and block-delimited statement pairs. Targets Clight directly.
Unaddressed locals become temporaries. Parameters remain addressable.
The ordinary SimplExpr pipeline creates addressable local variables
with a different transition budget.

The environment assumes LP64 and the stddef.h include declaring size_t
as unsigned long, eight-bit bytes, 32-bit int, ASCII-compatible UTF-8
and no substitutions in emitted names or body. The reader checks the
external names and declaration qualifiers against the ABI. Its result
can be compared to a delivered program without erasing any Clight fields.
This specifies one front end and makes no claim about other parsers. -/
namespace LeanC.Printer.Library
open LeanC.Native LeanC.Native.Heap
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.AST (ident cc_default)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq (posOfNat)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

namespace Reader
abbrev Chars := List Char
abbrev Scope := List (ident × Ctypes.type)
abbrev Parse (α : Type) := Chars → Option (α × Chars)

def skip (s : Chars) := s.dropWhile (fun c => c == ' ' || c == '\n')

/-- Keep the pointee qualifier until the interface has been checked.
The Clight pointer type by itself would lose this distinction. -/
def readTy : Parse (Bool × Ctypes.type)
  | 'c'::'o'::'n'::'s'::'t'::' '::'v'::'o'::'i'::'d'::' '::'*'::r =>
      some ((true,voidPtr),r)
  | 'v'::'o'::'i'::'d'::' '::'*'::r => some ((false,voidPtr),r)
  | 'c'::'o'::'n'::'s'::'t'::' '::'u'::'n'::'s'::'i'::'g'::'n'::'e'::'d'::' '::'c'::'h'::'a'::'r'::' '::'*'::r =>
      some ((true,ptrType Copy.byte),r)
  | 'u'::'n'::'s'::'i'::'g'::'n'::'e'::'d'::' '::'c'::'h'::'a'::'r'::' '::'*'::r =>
      some ((false,ptrType Copy.byte),r)
  | 'u'::'n'::'s'::'i'::'g'::'n'::'e'::'d'::' '::'c'::'h'::'a'::'r'::r => do
      return ((false,intType .u8),r)
  | 's'::'i'::'z'::'e'::'_'::'t'::r => do return ((false,intType .u64),r)
  | 'i'::'n'::'t'::r => do return ((false,intType .s32),r)
  | _ => none

def afterTy (ty : Ctypes.type) (tail : Chars) : Option Chars := do
  match ty with
  | .Tpointer .. => return skip tail
  | _ =>
    let ' '::r := tail | none
    return skip r

def number : Parse Nat
  | c::cs => do
    guard c.isDigit
    let digits := cs.takeWhile Char.isDigit
    guard (c ≠ '0' ∨ digits = [])
    let z := (c::digits).foldl (fun n d => n * 10 + (d.toNat - '0'.toNat)) 0
    return (z, cs.dropWhile Char.isDigit)
  | _ => none

def localId (isTemp : Bool) : Parse ident := fun cs => do
  let c::rest := cs | none
  guard (c == if isTemp then 't' else 'p')
  let (n,tail) ← number rest
  guard (n > 0)
  return (posOfNat n,tail)

def symbol (abi : Interface) : Parse ident := fun cs => do
  let token (c : Char) := c.isAlphanum || c == '_'
  let name := cs.takeWhile token
  let '('::rest := cs.dropWhile token | none
  let some (id,_) := abi.names.find? (fun item => item.2.toList == name) | none
  return (id,rest)

def declaration (isTemp : Bool) : Parse (Bool × ident × Ctypes.type) := fun cs => do
  let ((ro,ty),tail) ← readTy cs
  let (id,r) ← localId isTemp (← afterTy ty tail)
  return ((ro,id,ty),r)

def params (abi : Interface) (fn : ident) (idx : Nat) : Nat → Parse Scope
  | 0, _ => none
  | n+1, cs => do
    let ((ro,x),tail) ← declaration false cs
    guard (ro == abi.readOnly fn idx)
    match tail with
    | ')'::r => return ([x],r)
    | ','::r =>
      let (xs,rest) ← params abi fn (idx+1) n (skip r)
      return (x::xs,rest)
    | _ => none

def locals (abi : Interface) (fn : ident) : Nat → Parse Scope
  | 0, _ => none
  | n+1, cs => do
    match declaration true cs with
    | some ((ro,x),';'::r) =>
      guard (ro == abi.readOnlyTemp fn x.1)
      let (xs,rest) ← locals abi fn n (skip r)
      return (x::xs,rest)
    | _ => return ([],cs)

structure Bindings where
  abi : Interface
  functions : Scope
  args : Scope
  temps : Scope
  result : Ctypes.type

def pointer (t : Ctypes.type) := t = ptrType Copy.byte ∨ t = voidPtr
instance (t : Ctypes.type) : Decidable (pointer t) := by unfold pointer; infer_instance

def compatible (a b : Ctypes.type) := a = b ∨ (pointer a ∧ pointer b)
instance (a b : Ctypes.type) : Decidable (compatible a b) := by unfold compatible; infer_instance

def variableAt (env : Bindings) : Parse expr := fun cs => do
  let temp := cs.head? == some 't'
  let (id,tail) ← localId temp cs
  let ty ← (if temp then env.temps else env.args).lookup id
  return (if temp then .Etempvar id ty else .Evar id ty,tail)

def binary (a b : expr) (op : Cop.binary_operation) : Option expr := do
  let ta := typeof a
  let tb := typeof b
  match op with
  | .Oadd =>
    guard ((ta = intType .u64 ∨ ta = ptrType Copy.byte) ∧ tb = intType .u64)
    return .Ebinop op a b ta
  | .Olt =>
    guard (ta = intType .u64 ∧ tb = ta)
    return .Ebinop op a b (intType .s32)
  | .Oeq | .One =>
    guard ((ta = intType .s32 ∨ ta = intType .u64 ∨ pointer ta) ∧ tb = ta)
    return .Ebinop op a b (intType .s32)
  | .Osub =>
    guard ((ta = intType .s32 ∨ ta = intType .u64) ∧ tb = ta)
    return .Ebinop op a b ta
  | _ => none

def operator : Parse Cop.binary_operation
  | '+'::r => some (.Oadd,r)
  | '-'::r => some (.Osub,r)
  | '<'::r => some (.Olt,r)
  | '!'::'='::r => some (.One,r)
  | '='::'='::r => some (.Oeq,r)
  | _ => none

/-- Recursion consumes a delimiter. Only canonical UL literals in the
representable range are accepted. The types of names come from the file. -/
def expression (env : Bindings) : Nat → Parse expr
  | 0, _ => none
  | n+1, '('::'*'::cs => do
      let (a,')'::r) ← expression env n cs | none
      guard (typeof a = ptrType Copy.byte)
      return (.Ederef a (intType .u8),r)
  | n+1, '('::'!'::cs => do
      let (a,')'::r) ← expression env n cs | none
      return (.Eunop .Onotbool a (intType .s32),r)
  | n+1, '('::cs => do
      if let '('::tail := cs then
        if let some ((_,ty),')'::rest) := readTy tail then
          let (a,')'::r) ← expression env n rest | none
          guard ((pointer ty ∧ pointer (typeof a)) ∨ (¬pointer ty ∧ ¬pointer (typeof a)) ∨
            (ty = voidPtr ∧ typeof a = intType .u64))
          return (.Ecast a ty,r)
      let (a,' '::rest) ← expression env n cs | none
      let (op,' '::rest') ← operator rest | none
      let (b,')'::r) ← expression env n rest' | none
      return (← binary a b op,r)
  | _+1, c::cs => do
      if c.isDigit then
        let (z,tail) ← number (c::cs)
        if let 'U'::'L'::r := tail then
          guard (z < 18446744073709551616)
          return (integerLiteral .u64 z,r)
        guard (z < 2147483648)
        return (integerLiteral .s32 z,tail)
      variableAt env (c::cs)
  | _, _ => none

def arguments (env : Bindings) : List Ctypes.type → Parse (List expr)
  | [],')'::r => some ([],r)
  | ty::ts,cs => do
    let (a,tail) ← expression env 48 cs
    guard (compatible (typeof a) ty)
    let rest ← if ts.isEmpty then some tail else
      match tail with
      | ','::' '::r => some r
      | _ => none
    let (args,end') ← arguments env ts rest
    return (a::args,end')
  | _,_ => none

def call (env : Bindings) (dst : Option ident) : Parse statement := fun cs => do
  let (key,tail) ← symbol env.abi cs
  let some (.Tfunction tys ret cc) := env.functions.lookup key | none
  guard (env.args.lookup key = none)
  if let some i := dst then guard (env.temps.lookup i = some ret)
  let (args,';'::r) ← arguments env tys tail | none
  return (.Scall dst (.Evar key (.Tfunction tys ret cc)) args,r)

def statementAt (env : Bindings) (loop : Bool) : Nat → Parse statement
  | 0, _ => none
  | _+1, ';'::r => some (.Sskip,r)
  | _+1, 'b'::'r'::'e'::'a'::'k'::';'::r => do
    guard loop
    return (.Sbreak,r)
  | n+1, '{'::r => do
    let (first,tail) ← statementAt env loop n (skip r)
    let (second,rest) ← statementAt env loop n (skip tail)
    let '}'::end' := skip rest | none
    return (.Ssequence first second,end')
  | n+1, 'f'::'o'::'r'::' '::'('::';'::';'::')'::' '::'{'::r => do
    let (body,tail) ← statementAt env true n (skip r)
    let (step,rest) ← statementAt env true n (skip tail)
    let '}'::end' := skip rest | none
    return (.Sloop body step,end')
  | n+1, 'i'::'f'::' '::'('::r => do
    let (test,')'::' '::'{'::tail) ← expression env 48 r | none
    let (yes,more) ← statementAt env loop n (skip tail)
    let '}'::' '::'e'::'l'::'s'::'e'::' '::'{'::rest := skip more | none
    let (no,last) ← statementAt env loop n (skip rest)
    let '}'::end' := skip last | none
    return (.Sifthenelse test yes no,end')
  | _+1, 'r'::'e'::'t'::'u'::'r'::'n'::' '::r => do
    let (value,';'::tail) ← expression env 48 r | none
    guard (compatible (typeof value) env.result)
    return (.Sreturn (some value),tail)
  | _+1, cs => do
    if let some direct := call env none cs then return direct
    let (lhs,' '::'='::' '::tail) ← expression env 48 cs | none
    if let .Etempvar id _ := lhs then
      if let some direct := call env (some id) tail then return direct
    let (rhs,';'::rest) ← expression env 48 tail | none
    guard (typeof lhs = typeof rhs)
    match lhs with
    | .Etempvar id _ => return (.Sset id rhs,rest)
    | .Ederef .. => return (.Sassign lhs rhs,rest)
    | _ => none

def definition (abi : Interface) (previous : Scope) : Parse (ident × function) := fun cs => do
  let ((false,ret),tail) ← readTy cs | none
  let (id,r) ← symbol abi (← afterTy ret tail)
  guard (previous.lookup id = none)
  let (args,' '::'{'::more) ← params abi id 0 32 r | none
  let (temps,body) ← locals abi id 32 (skip more)
  guard ((args.map Prod.fst).Nodup ∧ (temps.map Prod.fst).Nodup)
  let (s,end') ← statementAt ⟨abi,previous,args,temps,ret⟩ false 48 body
  let '}'::'\n'::rest := skip end' | none
  return ((id,⟨ret,cc_default,args,[],temps,s⟩),rest)

/-- Each direct call must refer to a preceding declaration. No tokens
can remain after the final definition. -/
def definitions (abi : Interface) (previous : Scope) :
    Nat → Chars → Option (List (ident × function))
  | 0, _ => none
  | n+1, cs => do
    let ((key,f),tail) ← definition abi previous cs
    match tail with
    | [] => return [(key,f)]
    | '\n'::rest => return (key,f)::(← definitions abi ((key,type_of_function f)::previous) n rest)
    | _ => none
end Reader

def readChars (abi : Interface) (cs : List Char) : Option program := do
  guard (cs.take preamble.length = preamble.toList)
  let fns ← Reader.definitions abi [] abi.names.length (cs.drop preamble.length)
  let ids := fns.map Prod.fst
  let last ← ids.getLast?
  return ⟨fns.map (fun (key,f) => (key,.Gfun (.Internal f))),ids,last,[],PTree.empty _,rfl⟩

def readWith (abi : Interface) (bytes : ByteArray) : Option program := do
  readChars abi (← String.fromUTF8? bytes).toList

def readC := readWith memory

theorem read_utf8 (text : String) :
    readC text.toUTF8 = readChars memory text.toList := by
  have inverse : String.fromUTF8? text.toUTF8 = some text := by
    cases text with
    | ofByteArray bytes h => simp [String.fromUTF8?,h]
  unfold readC readWith
  rw [inverse]
  rfl

end LeanC.Printer.Library
