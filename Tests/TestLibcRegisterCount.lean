import Tests.TestLibcPrice

/-!
Does the number used in an import price have to be the count passed
by this caller? Recover that operand from the very registers consumed
by the linked call. Other argument values remain the responsibility of
the slice and conversion proofs.
-/
namespace Tests.LibcRegister
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.SizedCall
open Tests.LibcLimits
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
    let ctx := LibcRegistry.caller compareLib size (8 + size * 10) 4
      (LibcRegistry.body size loads).val cap
    LibcPrice.count compareLib (observeLength le countSlot) size ∧
      CExpr.ResourceProof ctx searchCall ∧
      ctx.coversCall (LibcRegistry.callerScope compareLib) searchSite (LibcRegistry.body size) ↔
    size = n ∧ n+1 ≤ cap := by
  intro ctx
  have read := observeLength_eq (slot := countSlot) fits (le := le) held.2.2.1
  have same : observeLength le countSlot = LibcPrice.env compareLib n := read
  rw [same, LibcPrice.count_iff _ _ _ fits]
  have price := LibcRegistry.caller_iff compareLib size (8+size*10) 4
    (LibcRegistry.body size loads).val cap
  have paid := LibcRegistry.caller_paid compareLib size
  have ok := (LibcRegistry.caller_iff compareLib ..).mp paid
  constructor
  · rintro ⟨eq,admitted⟩
    have bill := (price.mp admitted).2.2.2
    rw [LibcRegistry.body_loads,eq] at bill
    exact ⟨eq,bill⟩
  · rintro ⟨eq,bill⟩
    exact ⟨eq,price.mpr ⟨ok.1,ok.2.1,ok.2.2.1,by rw [LibcRegistry.body_loads,eq]; exact bill⟩⟩

theorem compare_count_iff {a b start off}
    (fits : InRange .u64 n) (held : LibcRegistry.saved le compareVars
      (LibcMemcmp.arguments a b start off n)) (size cap : Nat) :
    let ctx := limits compareScope compareSite LibcLimits.difference size (8+12*size) 5 cap
    CountAt compareParams compareArg ⟨2,by decide⟩ LibcPrice.compareLength
        (observeLength le countSlot) size ∧
      CExpr.ResourceProof ctx compareCall ∧
      ctx.coversCall compareScope compareSite (SizedCall.activation LibcLimits.difference 3 size) ↔
    size = n ∧ n*2+1 ≤ cap := by
  rw [observeLength_eq fits (slot := countSlot) (le := le) held.2.2.1]
  exact LibcPrice.compare_iff n size cap fits

end Tests.LibcRegister
