import LeanC.Native.VolatileStep
import LeanC.Native.EventResources

namespace LeanC.Native.Volatile
open LeanC.Native.Aggregate LeanC.Native.Resource
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.ScalarModel LeanC.Clight.FloatModel
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Ctypes CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events
open CompCert4Lean.Common.AST (ident memory_chunk type_of_chunk external_function)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Lib.Maps CompCert4Lean.Lib.Integers
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def inputEvent (k : ScalarKind) (id : ident) (ofs : ptrofs) (ev : event) :=
  ∃ x, InRange (register k) x ∧ ev = input k id ofs x

def outputEvent (k : ScalarKind) (id : ident) (ofs : ptrofs) (ev : event) :=
  ∃ z, scalarRange k z ∧ ev = output k id ofs z

def received (k : ScalarKind) (id : ident) (ofs : ptrofs) (dst : ident) (le : temp_env) (m : mem) : Post :=
  fun tr le' after => ∃ x, InRange (register k) x ∧ tr = [input k id ofs x] ∧ after = m ∧
    scalarRange k (result k x) ∧ le' = PTree.set dst (scalarDatum k (result k x)) le ∧
    (PTree.get dst le').bind (readBack k) = some (result k x)

def sent (k : ScalarKind) (id : ident) (ofs : ptrofs) (x : Int) (le : temp_env) (m : mem) : Post :=
  fun tr le' after => tr = [output k id ofs x] ∧ after = m ∧ le' = le

variable {scope : List Type} {ctx : ScopedDraft scope} {extras : Rules ctx.rs}
    {ge : genv} {e : env} {le : temp_env} {m : mem} {a rhs : expr}
    {k : ScalarKind} {id dst : ident} {b : block} {ofs : ptrofs}

theorem execute_read [Supports (eventHistory (inputEvent k id ofs)) extras ctx.store]
    (place : Place ge e le m a k id b ofs) (numeric : Numeric (symbols ge) k)
    (xi : ExternalCalls) (fn : function) (c : cont) (dst : ident) (size : Nat) :
    Executes (required extras) (withExtras oneStepCosts ctx.store) size xi ge fn c e le m
      (readCode k a dst) (received k id ofs dst le m) := by
  have actual := read_step place numeric xi fn c dst
  apply Executes.event (ctx := ctx) (extras := extras) (allowed := inputEvent k id ofs)
  · have fits : InRange (register k) 0 := by
      unfold register
      split <;> decide
    exact ⟨_,_,(actual _ _).mpr ⟨_,⟨0,fits,rfl,rfl⟩,rfl⟩⟩
  · intro tr next step
    obtain ⟨_,⟨x,fits,rfl,rfl⟩,rfl⟩ := (actual _ _).mp step
    refine ⟨_,_,rfl,⟨x,fits,rfl⟩,rfl,x,fits,rfl,rfl,in_range fits,rfl,?_⟩
    erw [PTree.gss,Option.bind_some]
    exact read_back (in_range fits)

theorem execute_write [Supports (eventHistory (outputEvent k id ofs)) extras ctx.store]
    {x : Int} {v : val} (place : Place ge e le m a k id b ofs) (range : scalarRange k x)
    (arg : ExactValue ge e le m rhs v)
    (cast : Cop.sem_cast v (typeof rhs) (qualifiedScalar k false) m = some (scalarDatum k x))
    (xi : ExternalCalls) (fn : function) (c : cont) (size : Nat) :
    Executes (required extras) (withExtras oneStepCosts ctx.store) size xi ge fn c e le m
      (writeCode k a rhs) (sent k id ofs x le m) := by
  have actual := write_step place range arg cast xi fn c
  apply Executes.event (ctx := ctx) (extras := extras) (allowed := outputEvent k id ofs)
  · exact ⟨_,_,(actual _ _).mpr ⟨rfl,rfl⟩⟩
  · intro tr next step
    obtain ⟨rfl,rfl⟩ := (actual _ _).mp step
    exact ⟨_,le,rfl,⟨x,range,rfl⟩,rfl,rfl,rfl,rfl⟩

end LeanC.Native.Volatile
