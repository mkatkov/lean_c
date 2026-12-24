import Tests.TestLibcRegister
import Tests.TestLibcPrice

/-!
Does the number used in an import price have to be the count passed
by this caller? Recover that operand from the very registers consumed
by the linked call. Other argument values remain the responsibility of
the slice and conversion proofs.
-/
namespace Tests.LibcRegister
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.SizedCall
open LeanC.LibcLimits
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- Observe only the selected U64 register, leaving every other slot
unspecified. No separately supplied size enters this environment. -/
def observeLength (le : temp_env) (slot : Nat) : IntegerBindings := fun j =>
  if j = slot then ((PTree.get (tempId slot) le).bind (observeInt .u64)).map (IntKind.u64, ·)
  else none

variable {le : temp_env} {n : Nat}

theorem observeLength_eq {slot : Nat} (fits : InRange .u64 n)
    (held : PTree.get (tempId slot) le = some (intValue .u64 n)) :
    observeLength le slot = fun j => if j = slot then some (IntKind.u64,(n : Int)) else none := by
  funext j
  simp [observeLength,held,observe_int fits]

/-- Each client appends the actuals to its two global bindings. -/
abbrev countSlot := (programFuncs declarations).length + 2

theorem search_count_iff {b start needle}
    (fits : InRange .u64 n) (held : LibcRegistry.saved le (LibcRegistry.vars compareLib)
      (LibcFunction.arguments b start n needle)) (size cap : Nat) :
    LibcPrice.Search compareLib (observeLength le countSlot) size (8+10*size) 4 cap ↔
    size = n ∧ n+1 ≤ cap := by
  have same : observeLength le countSlot = LibcPrice.env compareLib n :=
    observeLength_eq (slot := countSlot) fits (le := le) held.2.2.1
  rw [LibcPrice.search_iff,same,LibcPrice.count_iff _ _ _ fits]
  omega

theorem compare_count_iff {a b start off}
    (fits : InRange .u64 n) (held : LibcRegistry.saved le compareVars
      (LibcMemcmp.arguments a b start off n)) (size cap : Nat) :
    LibcPrice.Comparison (observeLength le countSlot) size cap ↔
    size = n ∧ n*2+1 ≤ cap := by
  rw [observeLength_eq fits (slot := countSlot) (le := le) held.2.2.1]
  exact LibcPrice.comparison_iff n size cap fits

end Tests.LibcRegister
