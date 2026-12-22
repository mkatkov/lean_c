import LeanC.Printer.Closed
import LeanC.Native.LibraryExport
import Examples.NativeControl

/-!
Can declarations for a delivered registry be recovered from header bytes,
including non-entry symbols? The existing body reader only covers one
int main(void). This experiment checks separate prototypes against the
exact delivered functions using checkedImport. It emits no function body.

The restricted reader assumes UTF-8, no macros, distinct generated external
names and the pinned x86-64 Linux scalar types (LP64). It does not establish
preprocessing or parsing by an ISO C implementation. Public names supplied
by a library and pointer qualifications remain separate obligations.
-/
namespace Tests.LibcDeclaration
open LeanC LeanC.Native LeanC.Native.Static LeanC.Clight
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.AST (ident cc_default prog_defmap)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq (posOfNat posToNat posOfNat_posToNat)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- The supplied entry binding is part of the reader's symbol table.
Every helper carries its original positive identifier in decimal. -/
def symbol (entry key : ident) : List Char :=
  if key = entry then "main".toList else 'l' :: 'c' :: (posToNat key).repr.toList

private def lookupName (entry : ident) : List Char → Option ident
  | ['m','a','i','n'] => some entry
  | 'l' :: 'c' :: digits => (String.ofList digits).toNat?.map posOfNat
  | _ => none

def decode (entry : ident) (s : List Char) : Option ident := do
  let key ← lookupName entry s
  guard (symbol entry key = s)
  return key

theorem decode_symbol (entry key : ident) : decode entry (symbol entry key) = some key := by
  have inverse : lookupName entry (symbol entry key) = some key := by
    by_cases eq : key = entry
    · subst key
      rw [symbol,ite_eq_left rfl]
      rfl
    · rw [symbol,ite_eq_right eq]
      change (String.ofList _).toNat?.map posOfNat = some key
      rw [String.ofList_toList,Nat.toNat?_repr, Option.map_some]
      exact congrArg some (posOfNat_posToNat key)
  rw [decode,inverse]
  simp [guard]

theorem distinct_names (entry : ident) : Function.Injective (symbol entry) := by
  intro a b same
  exact Option.some.inj (by rw [← decode_symbol entry a, same,decode_symbol])

private def vocabulary : List (String × Ctypes.type) :=
  [("int", intType .s32), ("unsigned int", intType .u32),
   ("signed char", intType .s8), ("unsigned char", intType .u8),
   ("short", intType .s16), ("unsigned short", intType .u16),
   ("long", intType .s64), ("unsigned long", intType .u64),
   ("float", floatType .binary32), ("double", floatType .binary64)]

private def spell (ty : Ctypes.type) : Option String :=
  (vocabulary.find? (fun item => decide (item.2 = ty))).map Prod.fst

def readType (word : String) : Option Ctypes.type :=
  (vocabulary.find? (fun item => item.1 == word)).map Prod.snd

private theorem scalar_codec (d : ScalarDecl) :
    ∃ word, spell (scalarExprType d) = some word ∧
      readType word = some (scalarExprType d) ∧ '\t' ∉ word.toList := by
  cases d with
  | integer k =>
    rw [scalarExprType]
    cases k.kind <;> exact ⟨_,rfl,rfl,by decide⟩
  | floating fmt => cases fmt <;> exact ⟨_,rfl,rfl,by decide⟩

private def ending := "(void);\n".toList
private def line (word : String) (name : List Char) :=
  (String.ofList (word.toList ++ '\t' :: (name ++ ending))).toUTF8

/-- Parse the complete file, rejecting extra text and malformed names. -/
def read (entry : ident) (bytes : ByteArray) : Option (ident × Ctypes.type) := do
  let cs := (← String.fromUTF8? bytes).toList
  let ty ← readType (String.ofList (cs.takeWhile (· != '\t')))
  let '\t' :: rest := cs.dropWhile (· != '\t') | none
  let n := rest.length - ending.length
  guard (rest.drop n = ending)
  let key ← decode entry (rest.take n)
  return (key,.Tfunction [] ty cc_default)

private theorem read_line {ty word} (typed : readType word = some ty)
    (ok : '\t' ∉ word.toList) (entry key : ident) :
    read entry (line word (symbol entry key)) = some (key,.Tfunction [] ty cc_default) := by
  have utf (s : String) : String.fromUTF8? s.toUTF8 = some s := by
    cases s with
    | ofByteArray bytes h => simp [String.fromUTF8?,h]
  have token (xs ys : List Char) (no : '\t' ∉ xs) :
      (xs ++ '\t' :: ys).takeWhile (· != '\t') = xs ∧
      (xs ++ '\t' :: ys).dropWhile (· != '\t') = '\t' :: ys := by
    induction xs with
    | nil => exact ⟨rfl,rfl⟩
    | cons x xs ih =>
      have ne : x ≠ '\t' := fun eq => no (eq ▸ List.mem_cons_self ..)
      obtain ⟨take,drop⟩ := ih (fun mem => no (.tail _ mem))
      simp [ne,take,drop]
  obtain ⟨take,drop⟩ := token word.toList (symbol entry key ++ ending) ok
  simp only [read,line,utf,bind,Option.bind_some,String.toList_ofList,take,drop]
  simp [typed,guard,decode_symbol]

variable {p : CProgram.{u}} {e : CExpr DraftCtx CInt32Type}
    {b : CFunc.Body.{u} [] e} {h : p.ClosedExpressions b}

/-- Emit one prototype from the program map. Restrict the public entry
point of this experiment to an existing closed-expression delivery. -/
def prototype (d : {code : program // h.Implements code}) (key : ident) : Option ByteArray := do
  guard (key ∈ d.val.prog_public)
  let some (.Gfun (.Internal fn)) := PTree.get key (prog_defmap (image d.val)) | none
  let .Tfunction [] ret cc := type_of_function fn | none
  guard (cc = cc_default)
  let word ← spell ret
  return line word (symbol d.val.prog_main key)

/-- The recovered prototype selects exactly the implementation in this
delivery, with its full return type and the default calling convention. -/
theorem recover (d : {code : program // h.Implements code})
    {slot : Nat} {α : Type} [IsCType α] {params : CVarScope []}
    {proto : CFunctionType params false α} {term : CExpr DraftCtx α}
    {body : CFunc.Body.{u} [] term}
    (found : programFindFunc p slot = some (mkFuncWithBody proto body)) :
    h.Implements d.val ∧
    ∃ bytes, prototype d (poolId 0 slot) = some bytes ∧
      read d.val.prog_main bytes =
        some (poolId 0 slot, .Tfunction [] (scalarExprType body.decl) cc_default) ∧
      (read d.val.prog_main bytes).bind (fun pair => checkedImport d.val pair.1 pair.2)
        = some body.closedFunction := by
  have use : checkedImport d.val (poolId 0 slot)
      (.Tfunction [] (scalarExprType body.decl) cc_default) = some body.closedFunction := by
    rw [d.property.exactCode]
    erw [checkedImport_iff h.distinct]
    have here := h.atSlot found
    exact ⟨List.mem_map_of_mem (f := Prod.fst) here,here,body.closedSignature⟩
  obtain ⟨pub,lookup,ty⟩ := checkedImport_map_iff.mp use
  obtain ⟨word,text,typed,ok⟩ := scalar_codec body.decl
  have parsed := read_line typed ok d.val.prog_main (poolId 0 slot)
  refine ⟨d.property,_,?_,parsed,?_⟩
  · change type_of_function body.closedFunction = _ at ty
    simp [prototype,guard,pub,lookup,ty,text]
  · rw [parsed]
    exact use

/-- The separate declaration and the existing body reader must agree
on the function they declare. Keep the original implementation evidence,
including its cost obligations. -/
theorem matches_body (f : Printer.File h) :
    h.Implements f.delivered.val ∧
    ∃ header c,
      prototype f.delivered f.delivered.val.prog_main = some header ∧
      Printer.readTyped f.bytes = some c ∧
      ∃ fd, (c.prog_main, .Gfun fd) ∈ c.prog_defs ∧
        read f.delivered.val.prog_main header = some (c.prog_main,Csyntax.type_of_fundef fd) := by
  obtain ⟨_,_,_,a,imageEq,_,_,parsed⟩ := f.recovery
  obtain ⟨checked,header,emit,back,_⟩ :=
    recover f.delivered (params := .nil) (proto := .mk) (body := b) h.entry
  have main : f.delivered.val.prog_main = poolId 0 p.main := by
    rw [checked.exactCode]
    rfl
  have name : poolId 0 p.main = poolId 0 0 := by rw [← main,imageEq]; rfl
  rw [h.signed,name] at back
  exact ⟨checked,header,_,main.symm ▸ emit,parsed,_,.head _,back⟩

section Regression
open Examples.BodyAdmission Examples.BodyAdmission.Registry

example : prototype firstImage (poolId 0 0) = some "int\tmain(void);\n".toUTF8 := rfl
example : prototype lastImage (poolId 0 0) = some "int\tlc2(void);\n".toUTF8 := rfl
example : prototype lastImage (poolId 0 1) = some "double\tlc3(void);\n".toUTF8 := rfl
example : prototype lastImage (poolId 0 2) = some "int\tmain(void);\n".toUTF8 := rfl
example : prototype lastImage (poolId 0 3) = none := rfl

/-- These delivered programs have distinct entries and identical entry
prototypes. A reader needs a symbol table or an identifier correspondence
proof to recover the original binding. -/
theorem entry_binding_required (parseName : ByteArray → Option ident) :
    ¬ ((prototype firstImage firstImage.val.prog_main).bind parseName =
        some firstImage.val.prog_main ∧
       (prototype lastImage lastImage.val.prog_main).bind parseName =
        some lastImage.val.prog_main) := by
  have same : prototype firstImage firstImage.val.prog_main =
      prototype lastImage lastImage.val.prog_main := rfl
  rw [same]
  exact fun pair => different_entry (Option.some.inj (pair.1.symm.trans pair.2))

#guard (read lastImage.val.prog_main "int\tmain(void);\nextra".toUTF8).isNone
#guard (read lastImage.val.prog_main "int\tlc4(void);\n".toUTF8).isNone
#guard ((read lastImage.val.prog_main "int\tlc3(void);\n".toUTF8).bind
  (fun pair => checkedImport lastImage.val pair.1 pair.2)).isNone

end Regression
end Tests.LibcDeclaration
