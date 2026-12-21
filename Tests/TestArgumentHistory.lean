import LeanC.Native.Contract.ArgumentHistory

/-! Why is arity part of the uniqueness theorem? Without fixing the
number of operands, any shorter prefix of a valid report also fits. -/
namespace TestArgumentHistory
open LeanC.Clight LeanC.Native LeanC.Native.Resource LeanC.Native.ArgumentHistory
open LeanC.Contracts.Table CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Values
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

theorem shorter {lit : CheckedStaticLiteral} {g : genv} {b : block} {xi : ExternalCalls}
    {logs : List (List (Cell lit))} {xs : History} {last : state}
    (h : Traced xi g lit b xs last logs) (n : Nat) :
    Traced xi g lit b xs last (logs.take n) := by
  induction logs generalizing xs n with
  | nil => simp [Traced]
  | cons js more ih =>
    cases n with
    | zero => trivial
    | succ n =>
      obtain ⟨log,f,p,q,k,e,le,m,mid,next,ys,split,path,rest⟩ := h
      exact ⟨log,f,p,q,k,e,le,m,mid,next,ys,split,path,ih rest n⟩

end TestArgumentHistory
