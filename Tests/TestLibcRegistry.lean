import Tests.TestLibcRegistrySource
import LeanC.Native.SavedArguments
import Tests.TestLibcClient

namespace Tests.LibcRegistry
open LeanC LeanC.Native LeanC.Native.Resource LeanC.Native.Parameters LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native.Heap LeanC.Tests.LibcLink
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Common.AST (ident cc_default)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

export LeanC.Contracts.Arguments (variableSlot variables)
export LeanC.Native.SavedArguments (Represents argumentsMatch saved saved_exact)

open LeanC.LibcMemchr LeanC.LibcFunction LeanC.LibcScan LeanC.LibcLimits
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
variable (client : CProgram.{0}) {ctx : Nat → ScopedDraft slots} {p : program}

def vars := variables Memchr.params (Memchr.args work cells client)
def args :=
  let offset := ((programFuncs (client.appendLibrary (Memchr.library work cells))).map CFunc.signature).length
  params.mapIdx fun i formal => expr.Etempvar (tempId (offset + i)) formal.2

/-- Use the exact caller declaration and complete type of the delivered
library. Source slot and Clight symbol belong to different namespaces.
The client program supplies only a scope. Hosted linking is still open. -/
theorem interface (ok : Implements ctx p) :
    callResolves (client.appendLibrary (Memchr.library work cells)) (site client).slot
      (site client).signature work cells ∧
    argumentsMatch (vars client)
      (args client) (params.map Prod.snd) ∧
    Represents Memchr.VoidPtr voidPtr ∧
    checkedImport p symbol (.Tfunction (params.map Prod.snd) voidPtr cc_default) =
      some (definition ok.admitted) :=
  ⟨Memchr.imported work cells client,
    ⟨.readOnly,rfl,.scalar (.integer (.fixed .s32)),rfl,
      .scalar (.integer (.fixed .u64)),rfl,trivial⟩,.pointer,ok.checked⟩

/-- A zero-price assumption passes the leaf check even on positive
lengths. The scan's activation charge rejects this substitution. -/
theorem underquoted (n : Nat) (pos : 0 < n) :
    let ctx := caller client n (8 + n*10) 4 0 (n+1)
    CExpr.ResourceProof ctx (source client) ∧
      (Memchr.declaration work cells).Accounted ctx (site client).slot ∧
      ¬ ctx.coversCall (callerScope client) (site client) (body n) := by
  intro ctx
  refine ⟨(expression_iff ..).mpr ?_,(fun _ => trivial),fun bad => Nat.not_le.mpr pos ((covers_iff ..).mp bad)⟩
  have exactPrice := (expression_iff ..).mp (caller_paid client n).1
  exact ⟨exactPrice.1,exactPrice.2.1,by omega⟩

/-- Instantiating the caller theorem now requires only the contents of
the argument registers. Their indices refer to the original variables.
The same n determines the source budget and the third actual. -/
theorem invoke {n start : Nat} {h : CHeap scalarTarget} {count : Int}
    (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩) (xs : Bytes n)
    {c : Int} {ids : Blocks} {m : mem} (ok : Implements ctx p)
    (fits : start + n ≤ count.toNat) (range : ∀ i, InRange .u8 (xs i)) (arg : InRange .s32 c)
    (world : Realizes h ids m) (agree : Agrees h (LibcBuffer.contents ref xs start) ids m)
    {e : env} {le : temp_env} (visible : PTree.get symbol e = none)
    (held : saved le (vars client) (arguments (ids ref.id) start n c))
    (xi : ExternalCalls) (fn : function) (k : cont) (dst : ident) :
    let callCtx := caller client n (8+n*10) 4 (body n loads).val (n+1)
    (ctx n).requiresCost ⟨work⟩ ⟨cells⟩ ∧
    (ctx n).requiresResources (body n) ∧
    CExpr.ResourceProof callCtx (source client) ∧
    callCtx.coversCall (callerScope client) (site client) (body n) ∧
    Resource.Executes standard (invocationCost standard pureCosts LibcClient.calleeCost)
      n xi (globalenv p) fn k e le m
      (callCode (some dst) symbol (params.map Prod.snd) voidPtr (args client))
      (fun tr out after => ∃ v, out = PTree.set dst v le ∧ LibcClient.result ref xs ids start c m tr v after) := by
  have size : InRange .u64 n := by
    have limit := extent_bound ref fits
    change 0 ≤ (n : Int) ∧ (n : Int) < 18446744073709551616
    omega
  have callee := activation (ctx := ctx n) (ok.admitted n)
  have paid := caller_paid client n
  refine ⟨callee.1,callee.2,paid.1,paid.2,?_⟩
  exact LibcClient.invoke ref xs ok fits range arg world agree visible
    (saved_exact (bindings (ids ref.id) start arg size) (interface client ok).2.1 held) xi fn k dst

end Tests.LibcRegistry
