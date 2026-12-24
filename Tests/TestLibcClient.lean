import Tests.TestLibcBuffer
import Tests.TestLibcFunction

/-! Compose the registered call with its caller. On a hit the returned
address must still support a load from the original allocation after
the callee's frame has been released. -/
namespace Tests.LibcClient
open LeanC LeanC.BoundedScan LeanC.Clight.IntegerModel LeanC.Native
open LeanC.Native.Heap LeanC.Native.Aggregate LeanC.Native.Resource
open LeanC.LibcScan LeanC.LibcFunction
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Lib.Maps
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

export LeanC.Native.SearchBinding.Callee (calleeCost result returnsAt)

variable {ctx : Nat → ScopedDraft LibcMemchr.slots} {p : program}
    {n start : Nat} {h : CHeap scalarTarget} {count : Int}
    (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩) (xs : Bytes n)
    {c : Int} {ids : Blocks} {m : mem}

theorem returns (ok : Implements ctx p)
    (fits : start + n ≤ count.toNat) (range : ∀ i, InRange .u8 (xs i)) (arg : InRange .s32 c)
    (world : Realizes h ids m) (agree : Agrees h (LibcBuffer.contents ref xs start) ids m)
    (xi : ExternalCalls) :
    Returns standard calleeCost n xi (globalenv p) (.Internal (definition ok.admitted))
      (arguments (ids ref.id) start n c) m (result ref xs ids start c m) :=
  returnsAt ref xs ok.admitted _ fits range arg world agree xi

/-- The caller receives the result in its own temporary. The existing
call rule charges dispatch and resumption in addition to the callee. -/
theorem invoke (ok : Implements ctx p)
    (fits : start + n ≤ count.toNat) (range : ∀ i, InRange .u8 (xs i)) (arg : InRange .s32 c)
    (world : Realizes h ids m) (agree : Agrees h (LibcBuffer.contents ref xs start) ids m)
    {e : env} {le : temp_env} {args : List expr} (visible : PTree.get symbol e = none)
    (actual : ExactArgs (globalenv p) e le m args [voidPtr,intType .s32,intType .u64]
      (arguments (ids ref.id) start n c)) (xi : ExternalCalls) (caller : function) (k : cont)
    (dst : ident) :
    Resource.Executes standard (invocationCost standard pureCosts calleeCost) n xi (globalenv p)
      caller k e le m (callCode (some dst) symbol [voidPtr,intType .s32,intType .u64] voidPtr args)
      (fun tr out after => ∃ v, out = PTree.set dst v le ∧ result ref xs ids start c m tr v after) := by
  have linked : Resolves (globalenv p) e symbol (.Internal (definition ok.admitted))
      [voidPtr,intType .s32,intType .u64] voidPtr := by
    have unique : ((Static.image p).prog_defs.map Prod.fst).Nodup := by
      rw [ok.exactCode]
      change [symbol].Nodup
      simp
    exact checkedImport_resolves unique ok.checked visible
  exact Resource.Executes.call (standard_tick _) linked actual
    (returns ref xs ok fits range arg world agree xi) (fun _ _ _ done => ⟨_,rfl,done⟩)

end Tests.LibcClient
