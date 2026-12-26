import LeanC.Contract.ProcedureSemantics
import LeanC.Native.ProcedureSequence

namespace LeanC
open Native Native.Heap Clight.IntegerModel
open LibcBuffer (byte)
open LibcDifference (Slice)
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

namespace Procedure.Invocation
variable {b : Procedure} {route : Route}

def spec : {b : Procedure} → {r : Route} → b.Invocation r → Native.ProcedureSequence.Spec r
  | _, _, .fill .. => Native.ProcedureSequence.fill
  | _, _, .record .. => Native.ProcedureSequence.record
  | _, _, .compose l r p _ => l.spec.seq r.spec p

theorem source (d : b.Invocation route) : d.spec.op = d.semantics := by
  induction d with
  | fill | record => rfl
  | compose _ _ _ _ l r =>
    change LeanC.ProcedureSequence.Semantics.seq (LeanC.ProcedureSequence.Semantics.adapt _ _)
      (LeanC.ProcedureSequence.Semantics.adapt _ _) = _
    rw [l,r]
    rfl

def lower : b.Invocation route → function
  | .fill paid => MemoryWriter.fill.lower paid
  | .record _ paid => Native.RecordClient.definition paid.ready
  | .compose _ _ p _ => Native.ProcedureSequence.definition p

theorem prototype (d : b.Invocation route) :
    type_of_fundef (.Internal d.lower) = Native.ProcedureSequence.prototype route := by
  cases d <;> rfl

def Implements : b.Invocation route → function → Prop
  | .fill .., fn => MemoryWriter.fill.Implements fn
  | .record .., fn => Native.RecordClient.Implements fn
  | .compose l r p _, fn =>
    type_of_fundef (.Internal fn) = Native.RecordClient.prototype ∧
      ∀ {ge}, Native.ProcedureSequence.Links ge empty_env p.first.toNat l.spec →
        Native.ProcedureSequence.Links ge empty_env p.second.toNat r.spec →
        Native.ProcedureSequence.Consumes ge fn (l.spec.seq r.spec p)

theorem lowering (d : b.Invocation route) : d.Implements d.lower := by
  cases d with
  | fill paid => exact MemoryWriter.fill.lowering paid
  | record _ paid => exact Native.RecordClient.lowering paid.ready
  | compose _ _ p _ => exact ⟨rfl,fun a b => Native.ProcedureSequence.lowering p a b⟩

end Procedure.Invocation

namespace Procedure.Prepared
variable {b : Procedure}

def lower : b.Prepared → function
  | .transfer op paid => op.lower paid
  | .threaded d => d.lower

def Implements (p : b.Prepared) (fn : function) : Prop :=
  match p with
  | .transfer op _ => op.Implements fn
  | .threaded d => d.Implements fn

theorem lowering (p : b.Prepared) : p.Implements p.lower := by
  cases p with
  | transfer op paid => exact op.lowering paid
  | threaded d => exact d.lowering

end Procedure.Prepared
end LeanC
