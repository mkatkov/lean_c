import LeanC.Native.Binding

/-! Can the existing parameter-frame rule supply the very same callee
arguments without assuming initialized temporaries at function entry? -/
namespace Tests.FormalArguments
open LeanC LeanC.Native LeanC.Native.Parameters LeanC.Native.Resource LeanC.Native.Aggregate
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Common.Memory
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

abbrev operands := formalOperands
export LeanC.Native.Parameters.Bound (forward)

variable {ge : genv} {e : env} {m next : mem} {ps : List Binding}

/-- This holds at the actual entry step, for any list of parameters,
including mixed pointer and integer arguments, and for any body. -/
theorem enter {initial after : mem} (frame : Frame ge ps initial e m next after)
    (ty : type) (body : statement) (xi : CompCert4Lean.Common.ExternalCalls.ExternalCalls)
    (k : cont) :
    let fn := functionBody (formals ps) ty body
    step1 xi ge (.Callstate (.Internal fn) (actuals ps) k initial)
      CompCert4Lean.Common.Events.E0 (.State fn body k e (create_undef_temps []) next) ∧
    ExactArgs ge e (create_undef_temps []) next (operands fn.fn_params)
      (ps.map Binding.type) (actuals ps) :=
  ⟨(frame.enterBody ty body xi k _ _).mpr ⟨rfl,rfl⟩,
    forward frame.bound _ ps (fun _ h => h)⟩

end Tests.FormalArguments
