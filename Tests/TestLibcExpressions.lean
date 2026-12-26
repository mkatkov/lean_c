import LeanC.Native.ByteProbe
import LeanC.Native.BoundedScan
import LeanC.Printer.Library

/-!
Can the expressions of the delivered scan be printed by composing
rules for Clight nodes? The existing closed reader handles just signed
arithmetic. This experiment establishes successful rendering for the
read-only scan expressions. It does not certify parsing or C execution.

The caller must supply valid disjoint C bindings for local and temporary
identifiers and evidence for a read-only byte view. Clight erases the
const qualifier. The cast spelling assumes C11 with eight-bit bytes,
32-bit int and size_t equal to 64-bit unsigned long.
-/
namespace Tests.LibcExpressions

open LeanC.Native LeanC.Native.Heap LeanC.Clight.IntegerModel
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq (intOfZ intOfZ_zOfInt)
open CompCert4Lean.Lib
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

export LeanC.Printer.Library (castText binaryText)
open LeanC.Printer.Library (expression operator)

/-- The scan dialect accepts read-only byte views. -/
abbrev render := expression false (fun _ => true)

variable {localName temp : ident → Option String} {slot : ident}
    {base cursor needle extent : expr} {s i c n : String}

theorem render_literal {x : Int} (fits : InRange .u64 x) :
    render localName temp (integerLiteral .u64 x) = some (x.repr ++ "UL") := by
  simp [integerLiteral,render,expression,guard,unsigned_long fits,intOfZ_zOfInt]

theorem render_guard (idx : temp slot = some i)
    (len : render localName temp extent = some n) :
    render localName temp (Scan.guard slot extent) = some (binaryText "<" i n) := by
  unfold render at *
  simp [Scan.guard,Copy.counter,expression,operator,idx,len]

theorem render_advance (idx : temp slot = some i) :
    ∃ a, Scan.advance slot = .Sset slot a ∧
      render localName temp a = some (binaryText "+" i "1UL") := by
  refine ⟨_,rfl,?_⟩
  have lit := @render_literal localName temp 1 (by decide)
  unfold render at *
  rw [expression,lit,Copy.counter,expression,idx]
  rfl

theorem render_null :
    render localName temp Scan.nullPtr = some "((void *)0UL)" := rfl

def addressText (s i : String) :=
  binaryText "+" (castText "const unsigned char *" s) (castText "size_t" i)

theorem render_address (ptr : render localName temp base = some s)
    (idx : render localName temp cursor = some i) :
    render localName temp (Scan.byteAddress base cursor) = some (addressText s i) := by
  unfold Scan.byteAddress addCode intCastCode
  unfold render at *
  rw [expression,expression,expression,ptr,idx]
  rfl

theorem render_hit (ptr : render localName temp base = some s)
    (idx : render localName temp cursor = some i) :
    render localName temp (Scan.hit base cursor) = some (castText "void *" (addressText s i)) := by
  have addr := render_address ptr idx
  unfold render at *
  rw [Scan.hit,expression,addr]
  rfl

theorem render_probe (ptr : render localName temp base = some s)
    (idx : render localName temp cursor = some i)
    (arg : render localName temp needle = some c) :
    render localName temp (Scan.probe base cursor needle) =
      some (binaryText "==" (castText "int" ("(*" ++ addressText s i ++ ")"))
        (castText "int" (castText "unsigned char" c))) := by
  unfold Scan.probe Scan.compareBytes intCastCode Pointer.loadCode indirectPlace
  have addr := render_address ptr idx
  unfold render at *
  rw [expression,expression,expression,expression,expression,addr,arg]
  rfl

-- Signed long and unsupported operations cannot be spelt as unsigned
-- long or fall through to an arbitrary alternative operation.
example : render localName temp (integerLiteral .s64 1) = none := rfl
example (a b : expr) :
    render localName temp (.Ebinop .Osub a b (intType .u64)) = none := rfl

end Tests.LibcExpressions
