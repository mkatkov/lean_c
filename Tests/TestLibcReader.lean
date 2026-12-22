import Tests.TestLibcDeclaration
import Tests.TestLibcFiles

/-!
Does the delivered library's actual UTF-8 file recover the same frame?
Use the existing declaration vocabulary and the pinned Csyntax to Clight
translation. This reader handles a restricted fully parenthesized grammar,
one public definition and explicit bindings. Assume C11 LP64, eight-bit
bytes, 32-bit int, size_t = unsigned long and no macro substitutions.
The proofs cover the two emitted files. General type checking, execution
preservation and correspondence with a production parser remain open.
-/
namespace Tests.LibcReader
open LeanC LeanC.Native LeanC.Native.Heap LeanC.Native.Resource
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Csyntax
open CompCert4Lean.Common.AST (ident cc_default)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

private abbrev Chars := List Char
private abbrev Scope := List (ident × Ctypes.type)
private abbrev Reader (α : Type) := Chars → Option (α × Chars)

private def skip (s : Chars) := s.dropWhile (fun c => c == ' ' || c == '\n')

/-- Keep the pointee qualifier until the interface has been checked.
The Clight pointer type by itself would lose this distinction. -/
private def readTy : Reader (Bool × Ctypes.type)
  | 'c'::'o'::'n'::'s'::'t'::' '::'v'::'o'::'i'::'d'::' '::'*'::r =>
      some ((true,voidPtr),r)
  | 'v'::'o'::'i'::'d'::' '::'*'::r => some ((false,voidPtr),r)
  | 'c'::'o'::'n'::'s'::'t'::' '::'u'::'n'::'s'::'i'::'g'::'n'::'e'::'d'::' '::'c'::'h'::'a'::'r'::' '::'*'::r =>
      some ((true,ptrType Copy.byte),r)
  | 'u'::'n'::'s'::'i'::'g'::'n'::'e'::'d'::' '::'c'::'h'::'a'::'r'::r => do
      return ((false,← LibcDeclaration.readType "unsigned char"),r)
  | 's'::'i'::'z'::'e'::'_'::'t'::r => do return ((false,← LibcDeclaration.readType "unsigned long"),r)
  | 'i'::'n'::'t'::r => do return ((false,← LibcDeclaration.readType "int"),r)
  | _ => none

private def afterTy (ty : Ctypes.type) (tail : Chars) : Option Chars := do
  match ty with
  | .Tpointer .. => return skip tail
  | _ =>
    let ' '::r := tail | none
    return skip r

/-- Names are provided by a symbol table, independently of the code.
All parameter and local identifiers in this grammar are one letter. -/
private def declaration (names : Char → Option ident) : Reader (Bool × ident × Ctypes.type) := fun cs => do
  let ((ro,ty),tail) ← readTy cs
  let c::rest ← afterTy ty tail | none
  let id ← names c
  return ((ro,id,ty),rest)

private def parameters (names : Char → Option ident) :
    Nat → Reader (List Bool × Scope)
  | 0, _ => none
  | n+1, cs => do
    let ((ro,x),tail) ← declaration names cs
    match tail with
    | ')'::r => return (([ro],[x]),r)
    | ','::r =>
      let ((qs,xs),rest) ← parameters names n (skip r)
      return ((ro::qs,x::xs),rest)
    | _ => none

private def locals (names : Char → Option ident) : Nat → Reader Scope
  | 0, _ => none
  | n+1, cs => do
    match declaration names cs with
    | some ((false,x),';'::r) =>
      let (xs,rest) ← locals names n (skip r)
      return (x::xs,rest)
    | _ => return ([],cs)

private def variableAt (names : Char → Option ident) (scope : Scope) (c : Char) :
    Option expr := do
  let i ← names c
  let ty ← scope.lookup i
  return .Evar i ty

private def binary (a b : expr) (op : Cop.binary_operation) : Option expr := do
  let ta := typeof a
  let tb := typeof b
  match op with
  | .Oadd =>
    guard ((ta = intType .u64 ∨ ta = ptrType Copy.byte) ∧ tb = intType .u64)
    return .Ebinop op a b ta
  | .Olt =>
    guard (ta = intType .u64 ∧ tb = ta)
    return .Ebinop op a b (intType .s32)
  | .Oeq | .Osub =>
    guard (ta = intType .s32 ∧ tb = ta)
    return .Ebinop op a b (intType .s32)
  | _ => none

private def operator : Reader Cop.binary_operation
  | '+'::r => some (.Oadd,r)
  | '-'::r => some (.Osub,r)
  | '<'::r => some (.Olt,r)
  | '='::'='::r => some (.Oeq,r)
  | _ => none

/-- Recursion consumes a delimiter. Only canonical UL literals in the
representable range are accepted. The types of names come from the file. -/
private def expression (names : Char → Option ident) (scope : Scope) : Nat → Reader expr
  | 0, _ => none
  | n+1, '('::'*'::cs => do
      let (a,')'::r) ← expression names scope n cs | none
      guard (typeof a = ptrType Copy.byte)
      return (.Evalof (.Ederef a (intType .u8)) (intType .u8),r)
  | n+1, '('::cs => do
      if let '('::tail := cs then
        if let some ((_,ty),')'::rest) := readTy tail then
          let (a,')'::r) ← expression names scope n rest | none
          return (.Ecast a ty,r)
      let (a,' '::rest) ← expression names scope n cs | none
      let (op,' '::rest') ← operator rest | none
      let (b,')'::r) ← expression names scope n rest' | none
      return (← binary a b op,r)
  | _+1, c::cs => do
      if c.isDigit then
        let digits := (c::cs).takeWhile Char.isDigit
        let 'U'::'L'::r := cs.dropWhile Char.isDigit | none
        let z := digits.foldl (fun n d => n * 10 + (d.toNat - '0'.toNat)) 0
        guard ((c ≠ '0' ∨ digits.length = 1) ∧ z < 18446744073709551616)
        return (.Eval (intValue .u64 z) (intType .u64),r)
      let a ← variableAt names scope c
      return (.Evalof a (typeof a),cs)
  | _, _ => none

/-- Each block consumes its closing brace. An empty body is Sskip.
An omitted for-condition is the nonzero integer constant 1. -/
private def block (names : Char → Option ident) (scope : Scope) (ret : Ctypes.type) :
    Nat → Reader statement
  | 0, _ => none
  | _+1, '}'::r => some (.Sskip,r)
  | n+1, cs => do
    let (s,r) ← (show Option (statement × Chars) from do
      match cs with
      | 'f'::'o'::'r'::' '::'('::';'::';'::')'::' '::'{'::more =>
        let (body,tail) ← block names scope ret n (skip more)
        return (.Sfor .Sskip (Printer.typedLiteral 1) .Sskip body,tail)
      | 'i'::'f'::' '::'('::more =>
        let (e,')'::' '::'{'::tail) ← expression names scope n more | none
        let (yes,' '::'e'::'l'::'s'::'e'::' '::'{'::tail') ← block names scope ret n (skip tail) | none
        let (no,rest) ← block names scope ret n (skip tail')
        return (.Sifthenelse e yes no,rest)
      | 'r'::'e'::'t'::'u'::'r'::'n'::' '::more =>
        let (e,';'::tail) ← expression names scope n more | none
        guard (typeof e = ret)
        return (.Sreturn (some e),tail)
      | c::' '::'='::' '::more =>
        let l ← variableAt names scope c
        let (e,';'::tail) ← expression names scope n more | none
        guard (typeof l = typeof e)
        return (.Sdo (.Eassign l e (typeof l)),tail)
      | _ => none)
    if let '}'::tail := skip r then return (s,tail)
    let (next,tail) ← block names scope ret n (skip r)
    return (.Ssequence s next,tail)

private def preamble := "#include <stddef.h>\n\n".toList

/-- Read exactly one exported definition. Require distinct bound
identifiers and reject any nonempty suffix after the final newline. -/
def read (exports : String → Option ident) (names : Char → Option ident)
    (bytes : ByteArray) : Option (ident × List Bool × function) := do
  let cs := (← String.fromUTF8? bytes).toList
  guard (cs.take preamble.length = preamble)
  let ((false,ret),r) ← readTy (cs.drop preamble.length) | none
  let start ← afterTy ret r
  let key ← exports (String.ofList (start.takeWhile (· != '(')))
  let '('::tail := start.dropWhile (· != '(') | none
  let ((qs,args),' '::'{'::rest) ← parameters names cs.length tail | none
  let (vars,start) ← locals names cs.length (skip rest)
  guard ((key :: (args ++ vars).map Prod.fst).Nodup)
  let (s,['\n']) ← block names (args ++ vars) ret cs.length start | none
  return (key,qs,⟨ret,cc_default,args,vars,s⟩)

/-- Single exported library definition in the same layout environment as
the delivered code. The symbol is not an assertion of hosted startup. -/
def unitOf (key : ident) (f : function) : program :=
  ⟨[(key,.Gfun (.Internal f))],[key],key,[],CompCert4Lean.Lib.Maps.PTree.empty _,rfl⟩

/-- Use one translation path for signature checks and execution proofs. -/
def observe {α : Type} (exports : String → Option ident) (names : Char → Option ident)
    (fresh : SimplExpr.FreshIdentContext) (input : ByteArray)
    (project : ident → List Bool → function → Clight.program → ident → Clight.function → α) :
    Option α := do
  let (key,qs,f) ← read exports names input
  let .OK p := SimplExpr.transl_program fresh (unitOf key f) | none
  let [(id,.Gfun (.Internal g))] := p.prog_defs | none
  return project key qs f p id g

private def translate (exports : String → Option ident) (names : Char → Option ident)
    (fresh : SimplExpr.FreshIdentContext) (input : ByteArray) :=
  observe exports names fresh input fun key qs f p id g =>
    (key,qs,type_of_function f,id,Clight.type_of_function g,g.fn_params,g.fn_vars,g.fn_temps,p.prog_public)

/-- After SimplExpr each delivered temporary has become a declared local.
Measure both declaration lists under the *same* environment. -/
def Recovered (exports : String → Option ident) (names : Char → Option ident)
    (fresh : SimplExpr.FreshIdentContext) (input : ByteArray)
    (original : Clight.program) (key : ident) (qs : List Bool) (fn : Clight.function)
    (before after : Nat) : Prop :=
  ∃ f p g, read exports names input = some (key,qs,f) ∧
    checkedImport original key (type_of_function f) = some fn ∧
    SimplExpr.transl_program fresh (unitOf key f) = .OK p ∧
    p.prog_defs = [(key,.Gfun (.Internal g))] ∧
    checkedImport p key (type_of_function f) = some g ∧
    g.fn_params = fn.fn_params ∧ g.fn_vars = fn.fn_temps ∧ g.fn_temps = [] ∧
    (∀ ge, frameBytes ge (g.fn_params ++ g.fn_vars) = after ∧
      frameBytes ge (fn.fn_params ++ fn.fn_vars) = before) ∧ p ≠ original

private theorem recover {exports names fresh input original key qs fn before after ty}
    (checked : checkedImport original key ty = some fn)
    (here : original.prog_defs = [(key,.Gfun (.Internal fn))])
    (amount : ∀ ge, frameBytes ge (fn.fn_params ++ fn.fn_temps) = after ∧
      frameBytes ge (fn.fn_params ++ fn.fn_vars) = before)
    (changed : before ≠ after)
    (h : translate exports names fresh input =
      some (key,qs,ty,key,ty,fn.fn_params,fn.fn_temps,[],[key])) :
    Recovered exports names fresh input original key qs fn before after := by
  unfold translate observe at h
  cases e : read exports names input with
  | none => simp [e] at h
  | some result =>
    obtain ⟨id,flags,f⟩ := result
    simp only [e,bind,Option.bind_some] at h
    cases tr : SimplExpr.transl_program fresh (unitOf id f) with
    | Error msg => simp [tr] at h
    | OK p =>
      simp only [tr] at h
      split at h
      · rename_i id' g defs
        obtain ⟨k,r₁⟩ := Prod.mk.inj (Option.some.inj h)
        obtain ⟨q,r₂⟩ := Prod.mk.inj r₁
        obtain ⟨ft,r₃⟩ := Prod.mk.inj r₂
        obtain ⟨k',r₄⟩ := Prod.mk.inj r₃
        obtain ⟨gt,r₅⟩ := Prod.mk.inj r₄
        obtain ⟨ps,r₆⟩ := Prod.mk.inj r₅
        obtain ⟨vars,r₇⟩ := Prod.mk.inj r₆
        obtain ⟨temps,pub⟩ := Prod.mk.inj r₇
        subst id flags id' ty
        refine ⟨f,p,g,e,checked,tr,defs,?_,ps,vars,temps,?_,?_⟩
        · have unique : ((Static.image p).prog_defs.map Prod.fst).Nodup := by
            change (p.prog_defs.map Prod.fst).Nodup
            simp [defs]
          apply (checkedImport_iff unique).mpr
          refine ⟨by simp [pub],?_,gt⟩
          change (key,_) ∈ p.prog_defs
          rw [defs]
          exact .head _
        · rw [ps,vars]
          exact amount
        · intro same
          rw [same,here] at defs
          cases defs
          have a := amount (Clight.globalenv original)
          exact changed (a.2.symm.trans (vars.symm ▸ a.1))
      · contradiction

theorem utf (s : String) : String.fromUTF8? s.toUTF8 = some s := by
  cases s with
  | ofByteArray bytes h => simp [String.fromUTF8?,h]

section Search
open Tests.LibcFunction
def searchNames : Char → Option ident
  | 's' => some baseId
  | 'c' => some needleId
  | 'n' => some extentId
  | 'i' => some cursorId
  | _ => none

def searchSymbol (s : String) := if s = "lc_memchr" then some symbol else none

set_option maxRecDepth 6000 in
theorem memchr {ctx : Nat → ScopedDraft LibcMemchr.slots}
    (d : {p : Clight.program // Implements ctx p}) (fresh : SimplExpr.FreshIdentContext) :
    Implements ctx d.val ∧ Recovered searchSymbol searchNames fresh (LibcBytes.bytes d)
      d.val symbol [true,false,false] (definition d.property.admitted) 20 28 := by
  refine ⟨d.property,recover d.property.checked ?_ (fun _ => ⟨rfl,rfl⟩) (by decide) ?_⟩
  · exact congrArg (fun p : Clight.program => p.prog_defs) d.property.exactCode
  · have eq : d = deliver d.property.admitted := Subtype.ext d.property.exactCode
    rw [eq]
    simp only [translate,observe,read,LibcBytes.bytes,utf]
    rfl
end Search

section Compare
open Tests.LibcMemcmp
def compareNames : Char → Option ident
  | 'a' => some leftId
  | 'b' => some rightId
  | 'n' => some extentId
  | 'i' => some cursorId
  | 'd' => some savedId
  | _ => none

def compareSymbol (s : String) := if s = "lc_memcmp" then some symbol else none

set_option maxRecDepth 6000 in
theorem memcmp {ctx : Nat → ScopedDraft LibcLimits.pairSlots}
    (d : {p : Clight.program // Implements ctx p}) (fresh : SimplExpr.FreshIdentContext) :
    Implements ctx d.val ∧ Recovered compareSymbol compareNames fresh (LibcMemcmpBytes.bytes d)
      d.val symbol [true,true,false] (definition d.property.admitted) 24 36 := by
  refine ⟨d.property,recover d.property.checked ?_ (fun _ => ⟨rfl,rfl⟩) (by decide) ?_⟩
  · exact congrArg (fun p : Clight.program => p.prog_defs) d.property.exactCode
  · have eq : d = deliver d.property.admitted := Subtype.ext d.property.exactCode
    rw [eq]
    simp only [translate,observe,read,LibcMemcmpBytes.bytes,utf]
    rfl
end Compare

/-- Even a valid signature cannot conceal an unbound name, a repeated
parameter or additional bytes following the body. -/
private def parses (s : String) := (read searchSymbol searchNames
  ("#include <stddef.h>\n\n" ++ s).toUTF8).isSome

#guard parses "void *lc_memchr(const void *s, int c, size_t n) { return ((void *)s); }\n"
#guard !parses "void *lc_memchr(const void *s, int c, size_t n) { return ((void *)i); }\n"
#guard !parses "void *lc_memchr(const void *s, int c, size_t c) { return ((void *)s); }\n"
#guard !parses "void *lc_memchr(const void *s, int c, size_t n) { return ((void *)s); }\nx"
#guard !parses "void *lc_memchr(const void *s, intc, size_t n) { return ((void *)s); }\n"

end Tests.LibcReader
