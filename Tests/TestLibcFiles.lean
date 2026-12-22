import Tests.TestLibcFunction
import Tests.TestLibcMemcmp
import Tests.TestLibcExpressions
import Tests.TestLibcStatements

/-!
Experimental C11 output for the delivered byte scans. The external
name and pointee qualifier are source interface information. The body,
formal types, temporary declarations and operands come from the Clight
image. Assumes eight-bit bytes, 32-bit int and size_t = unsigned long
on LP64. Successful printing does not establish frontend preservation.
-/
namespace Tests
open LeanC LeanC.Native LeanC.Native.Heap
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.AST (ident cc_default)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

private def typeName (ty : Ctypes.type) (readOnly : Bool) : Option String :=
  if ty = voidPtr then some (if readOnly then "const void *" else "void *")
  else if ty = intType .s32 then some "int "
  else if ty = intType .u64 then some "size_t "
  else none

private def formal (paramName : ident → Option String) (p : ident × Ctypes.type) : Option String := do
  return (← typeName p.2 true) ++ (← paramName p.1)

private def temporary (tempName : ident → Option String) (p : ident × Ctypes.type) : Option String := do
  return "  " ++ (← typeName p.2 false) ++ (← tempName p.1) ++ ";\n"

/-- Both library interfaces use read-only pointer parameters. Names
are supplied separately because Clight identifiers are numbers. -/
private def renderLibrary (symbol : ident) (name : String)
    (paramName tempName : ident → Option String) (p : program) : Option String := do
  let [(id,.Gfun (.Internal f))] := p.prog_defs | none
  guard (id == symbol && p.prog_public == [id])
  guard (f.fn_callconv = cc_default ∧ f.fn_vars = [])
  let ret ← typeName f.fn_return false
  let args ← f.fn_params.mapM (formal paramName)
  let locals ← f.fn_temps.mapM (temporary tempName)
  let body ← LibcStatements.render (LibcExpressions.render paramName tempName) tempName f.fn_body 1
  return "#include <stddef.h>\n\n" ++ ret ++ name ++ "(" ++ String.intercalate ", " args ++
    ") {\n" ++ String.join locals ++ body ++ "}\n"

namespace LibcBytes
open LibcFunction

private def paramName (id : ident) : Option String :=
  if id == baseId then some "s" else if id == needleId then some "c"
  else if id == extentId then some "n" else none

private def tempName (id : ident) : Option String :=
  if id == cursorId then some "i" else none

private def render := renderLibrary symbol "lc_memchr" paramName tempName

variable {ctx : Nat → ScopedDraft LibcMemchr.slots}

/-- A delivered library image is the only input to the file producer. -/
theorem total (d : {p : program // Implements ctx p}) :
    (render d.val).isSome = true := by
  rw [d.property.exactCode]
  rfl

def bytes (d : {p : program // Implements ctx p}) :=
  ((render d.val).get (total d)).toUTF8

theorem emitted (d : {p : program // Implements ctx p}) :
    Implements ctx d.val ∧ ∃ text, render d.val = some text ∧ bytes d = text.toUTF8 :=
  ⟨d.property,_,(Option.some_get (total d)).symm,rfl⟩

end LibcBytes

namespace LibcMemcmpBytes
open LibcMemcmp

private def paramName (id : ident) : Option String :=
  if id == leftId then some "a" else if id == rightId then some "b"
  else if id == extentId then some "n" else none

private def tempName (id : ident) : Option String :=
  if id == cursorId then some "i" else if id == savedId then some "d" else none

private def render := renderLibrary symbol "lc_memcmp" paramName tempName

variable {ctx : Nat → ScopedDraft LibcLimits.pairSlots}

/-- A delivered library image is the only input to the file producer. -/
theorem total (d : {p : program // Implements ctx p}) :
    (render d.val).isSome = true := by
  rw [d.property.exactCode]
  rfl

def bytes (d : {p : program // Implements ctx p}) :=
  ((render d.val).get (total d)).toUTF8

theorem emitted (d : {p : program // Implements ctx p}) :
    Implements ctx d.val ∧ ∃ text, render d.val = some text ∧ bytes d = text.toUTF8 :=
  ⟨d.property,_,(Option.some_get (total d)).symm,rfl⟩

end LibcMemcmpBytes
end Tests
