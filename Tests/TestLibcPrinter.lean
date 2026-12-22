import LeanC.Printer.Closed

/-!
Which parts of a public libc declaration survive in a Clight program?
Use the pinned x86-64 Linux model, with signed 32-bit int, unsigned
64-bit size_t and the default calling convention. The tests concern
Clight types, linkage and the existing closed printer. No C is emitted.
-/
namespace TestLibcPrinter
open LeanC.Native LeanC.Printer
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.AST (cc_default ident)
open CompCert4Lean.Foundation.RocqString.Rocq.Coq.Strings.String (string)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

abbrev voidPtr := Ctypes.Tpointer .Tvoid Ctypes.noattr

/-- The Clight type expected for memchr. Public spelling and pointee
const qualification require independent evidence. -/
abbrev args := [voidPtr, intType .s32, intType .u64]
abbrev prototype := Ctypes.Tfunction args voidPtr cc_default

/-- Even the choice of an arbitrary attribute transformation on the
pointee leaves this declaration unchanged. The pointer's own attributes
are a separate field. -/
theorem void_attributes_erased (qualify : Ctypes.attr → Ctypes.attr) (pointer : Ctypes.attr)
    (rest : List Ctypes.type) (result : Ctypes.type) :
    Ctypes.Tfunction (.Tpointer (Ctypes.change_attributes qualify .Tvoid) pointer :: rest)
      result cc_default =
    Ctypes.Tfunction (.Tpointer .Tvoid pointer :: rest) result cc_default := rfl

/-- In every actual Clight call the full declaration has to match. -/
theorem dispatch_type {xi ge enter caller result callee actual k e le m t fd vs k' m'
    tys ret cc}
    (classified : Cop.classify_fun (typeof callee) = .fun_case_f tys ret cc)
    (call : step xi ge enter (.State caller (.Scall result callee actual) k e le m) t
      (.Callstate fd vs k' m')) :
    type_of_fundef fd = .Tfunction tys ret cc := by
  cases call with
  | step_call _ _ _ _ _ _ _ _ _ _ _ _ _ _ hc _ _ _ ht =>
    rw [classified] at hc
    cases hc
    exact ht

/-- Once the symbol is chosen, check the linked definition against each
component of the declaration. The argument names may differ. -/
theorem linked_type_iff (name : string) (fn : function) (tys : List Ctypes.type)
    (ret : Ctypes.type) (cc : CompCert4Lean.Common.AST.calling_convention) :
    let abi := Ctypes.signature_of_type tys ret cc
    let decl : fundef := .External (.EF_external name abi) tys ret cc
    (∃ fd, Ctypes.link_fundef decl (.Internal fn) = some fd ∧
      type_of_fundef fd = type_of_fundef decl) ↔
    Ctypes.type_of_params fn.fn_params = tys ∧ fn.fn_return = ret ∧ fn.fn_callconv = cc := by
  simp [Ctypes.link_fundef, type_of_fundef, type_of_function]

/-- Changing just size_t to a signed 64-bit parameter preserves the ABI
signature. At an already resolved symbol the external-to-internal link
still succeeds. The declared type needed for dispatch nevertheless fails. -/
theorem signed_count (name : string) (fn : function)
    (impl : type_of_function fn =
      .Tfunction [voidPtr, intType .s32, intType .s64] voidPtr cc_default) :
    let abi := Ctypes.signature_of_type args voidPtr cc_default
    Ctypes.signature_of_type (Ctypes.type_of_params fn.fn_params) fn.fn_return fn.fn_callconv = abi ∧
    Ctypes.link_fundef (.External (.EF_external name abi) args voidPtr cc_default)
      (.Internal fn) = some (.Internal fn) ∧
    type_of_fundef (.Internal fn) ≠ prototype := by
  refine ⟨?_, rfl, ?_⟩
  · simp only [type_of_function, Ctypes.type.Tfunction.injEq] at impl
    rw [impl.1, impl.2.1, impl.2.2]
    rfl
  change type_of_function fn ≠ prototype
  rw [impl]
  decide

theorem no_signed_dispatch {xi ge enter caller result callee actual k e le m t vs k' m' fn}
    (classified : Cop.classify_fun (typeof callee) = .fun_case_f args voidPtr cc_default)
    (impl : type_of_function fn =
      .Tfunction [voidPtr, intType .s32, intType .s64] voidPtr cc_default) :
    ¬ step xi ge enter (.State caller (.Scall result callee actual) k e le m) t
      (.Callstate (.Internal fn) vs k' m') := by
  intro call
  have required : type_of_function fn = prototype := dispatch_type classified call
  rw [impl] at required
  cases required

/-- The current closed printer admits only a no-argument signed entry,
even if a second definition is unused. -/
theorem printable_signature {code : program} {name : ident} {fd : fundef}
    (ok : Printable code) (decl : (name, .Gfun fd) ∈ code.prog_defs) :
    type_of_fundef fd = .Tfunction [] (intType .s32) cc_default := by
  obtain ⟨e, _, rfl, _⟩ := ok
  simp only [entry, entryBody, List.mem_singleton] at decl
  cases decl
  rfl

theorem excludes_memchr {code : program} {name : ident} {fd : fundef}
    (decl : (name, .Gfun fd) ∈ code.prog_defs) (ty : type_of_fundef fd = prototype) :
    ¬ Printable code := by
  intro ok
  have h := printable_signature ok decl
  rw [ty] at h
  cases h

/-- The reader has the same limitation on all inputs, including bytes
that were never produced by the printer. -/
theorem reader_signature {bytes : ByteArray} {code : Csyntax.program} {name : ident}
    {fd : Csyntax.fundef} (ok : readTyped bytes = some code)
    (decl : (name, .Gfun fd) ∈ code.prog_defs) :
    Csyntax.type_of_fundef fd = .Tfunction [] (intType .s32) cc_default := by
  simp only [readTyped, bind, Option.bind_eq_some_iff, Option.pure_def, Option.some.injEq] at ok
  obtain ⟨_, _, _, _, _, _, _, _, rfl⟩ := ok
  simp only [typedEntry, List.mem_singleton] at decl
  cases decl
  rfl

end TestLibcPrinter
