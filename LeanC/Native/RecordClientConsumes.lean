import LeanC.Contract.Procedure
import LeanC.Native.RecordClientCalls

namespace LeanC
open Native Native.Heap Clight.IntegerModel
open LibcBuffer (byte)
open LibcDifference (Slice)
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

namespace Native.RecordClient

def Consumes (ge : genv) (f : function) : Prop :=
  ∀ {h : CHeap scalarTarget} {dn c : Int} {start n : Nat}
    {ref : CDynamicMemoryBlock h ⟨byte,dn⟩} {w : Contents} {xs : LibcScan.Bytes n}
    {ids : Blocks} {m : mem}, ValidContents h w → Slice w ref start xs →
    InRange .s32 c → Realizes h ids m → Agrees h w ids m → ∀ xi : ExternalCalls,
      ExecutesCall f ref start xs c w ids m xi ge

def Implements (fn : function) : Prop :=
  type_of_fundef (.Internal fn) = prototype ∧
  ∀ {ge a b c}, Links ge empty_env a b c → Consumes ge fn

theorem lowering {ctx} (paid : LeanC.RecordClient.Ready ctx) :
    Implements (definition paid) :=
  ⟨signature paid,fun links => fun ok s arg world agree xi => run paid links ok s arg world agree xi⟩

end Native.RecordClient

end LeanC
