import LeanC.Native.FieldUpdate
import LeanC.Native.CertifiedField
import LeanC.Native.StoreResources

namespace LeanC.Native.Resource
open LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.ObjectModel LeanC.Clight.IntegerModel LeanC.Clight.ScalarModel
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Integers
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof
open CompCert4Lean.Common.Events (E0)

variable {scope : List Type} {S α : Type} [IsCType S] [IsCType α]
    {base : CVarRef (ScopedDraft scope) S} {source : CExpr (ScopedDraft scope) α}
    {path : List Nat} {fs : List Type} {u' v : Bool} {tag : Nat} {ds : MemberEncodings fs}
    {ce : composite_env} {out : Selection × expr} {k : IntKind} {w : Nat}
    {Input : Type u} {bindings : Input → IntegerBindings} {d : IntegerDecl} {value : Input → Int}

/-- The readback is available in every matching environment, in the
actual post-memory. It is a consequence of the assignment. Executing a
second statement to consume it incurs a separate transition. -/
def updatePost (slot : Nat) (first : Selection) (ce : composite_env) (a : expr) (k : IntKind)
    (w : Nat) (x : Int) (b : block) (le : temp_env) (m : mem) : Post :=
  fun tr le' after => tr = E0 ∧ le' = le ∧ ∃ off bf,
    coordinates ce a = some (off,bf) ∧ Packed.Written a b (Ptrofs.repr (zOfInt off)) bf k w x m after ∧
    ∀ (ge : genv) (e : env) (temps : temp_env), ge.genv_cenv = ce →
      PTree.get (tempId slot) e = some (b, annotation first) →
      ExactValue ge e temps after a (intValue (bitResultKind k w) (windowValue k.signed w x))

/-- Fix the target of a packed write before choosing its right operand.
The field certificate determines the assignment for both inline operands
and temporaries produced by a call. -/
def bitAssignment (cert : PathCorrect base source path u' tag v ds ce out)
    (small : FitsPointer ce (annotation (root u' tag v ds)))
    (ok : readable out.1 = some (.sliceRead k w)) :
    {write : expr → statement //
      PathCorrect base source path u' tag v ds ce out ∧
      readable out.1 = some (.sliceRead k w) ∧ FitsPointer ce (annotation (root u' tag v ds)) ∧
      write = statement.Sassign out.2} :=
  ⟨statement.Sassign out.2,cert,ok,small,rfl⟩


/-- The final assignment accepts any operand proved to deliver this
integer in the current state. A call may have changed the memory and
temporary environment before this step. -/
theorem bitUpdateStep (ctx : ScopedDraft scope) (extras : Rules ctx.rs)
    [Supports storeHistory extras ctx.store] (size : Nat)
    (cert : PathCorrect base source path u' tag v ds ce out)
    (small : FitsPointer ce (annotation (root u' tag v ds)))
    (ok : readable out.1 = some (.sliceRead k w))
    {raw x : Int} {src : IntKind} {arg : expr} {ge e le m b off bf}
    (ready : InitializedAt base.toNat (root u' tag v ds) ce out.2 (.sliceRead k w) raw ge e m b off bf)
    (writable : Mem.valid_access m (readChunk (.sliceRead k w)) b (zOfInt off) .Writable)
    (ty : typeof arg = intType src) (inRange : InRange src x)
    (eval : ExactValue ge e le m arg (intValue src x))
    (xi : CompCert4Lean.Common.ExternalCalls.ExternalCalls) (fn : function) (c : cont) :
    Executes (required extras) (withExtras oneStepCosts ctx.store) size xi ge fn c e le m
      (.Sassign out.2 arg) (updatePost base.toNat (root u' tag v ds) ce out.2 k w x b le m) := by
  obtain ⟨envEq,init,binding,coords,load⟩ := ready
  obtain ⟨_, _, slice, fits, range, measured, loc⟩ := cert.exact ge envEq
  rw [envEq] at measured
  obtain ⟨rfl,rfl⟩ := Prod.mk.inj (Option.some.inj (coords.symm.trans measured))
  have unsigned := range.unsigned (envEq.symm ▸ small)
  obtain ⟨after, written, step⟩ := Packed.update_at slice fits (loc binding le m) cert.targetType ok init
    (by rw [Mem.loadv, unsigned]; exact load) (by rw [unsigned]; exact writable)
    ty inRange eval
  obtain ⟨_, stored⟩ := written.store
  refine Executes.store (ctx := ctx) (extras := extras) stored (step xi fn c) ?_ _
  refine ⟨rfl, rfl, off, bf, coords, written, ?_⟩
  intro ge' e' temps envEq' binding'
  obtain ⟨_, _, _, _, _, measured', loc'⟩ := cert.exact ge' envEq'
  rw [envEq'] at measured'
  obtain ⟨rfl,rfl⟩ := Prod.mk.inj (Option.some.inj (coords.symm.trans measured'))
  exact written.read (loc' binding' temps after)

/-- Clight assignment is a statement over two existing source expressions.
The left operand supplies the registered path. The right operand supplies
a checked integer expression that may depend on the input. -/
def certifyBitUpdateIn (ctx : ScopedDraft scope) (extras : Rules ctx.rs)
    [Supports storeHistory extras ctx.store] (size : Input → Nat) (raw : Input → Int)
    (cert : PathCorrect base source path u' tag v ds ce out)
    (rhs : CheckedInteger (ScopedDraft scope) bindings d value)
    (resources : CExpr.ResourceProof ctx source (storeRhs rhs.term.expr))
    (small : FitsPointer ce (annotation (root u' tag v ds)))
    (ok : readable out.1 = some (.sliceRead k w) := by rfl) :
    Certified ctx extras source (write := storeRhs rhs.term.expr)
      (fun src code => PathCorrect base src path u' tag v ds ce out ∧
        readable out.1 = some (.sliceRead k w) ∧ FitsPointer ce (annotation (root u' tag v ds)) ∧
        ∃ arg, IntegerCorrect d rhs.term.expr bindings value arg ∧ code = .Sassign out.2 arg)
      (fun i : Input × block => size i.1)
      (fun i _ ge e le m => IntegerMatches (bindings i.1) le ∧ ∃ off bf,
        InitializedAt base.toNat (root u' tag v ds) ce out.2 (.sliceRead k w) (raw i.1) ge e m i.2 off bf ∧
        Mem.valid_access m (readChunk (.sliceRead k w)) i.2 (zOfInt off) .Writable)
      (fun i le m => updatePost base.toNat (root u' tag v ds) ce out.2 k w (value i.1) i.2 le m) := by
  have arg := integer_lowering rhs
  let write := bitAssignment cert small ok
  obtain ⟨valid,kind,fit,exactCode⟩ := write.property
  refine ⟨resources.transfer rfl,write.val (lowerInteger rhs.term.tree),oneStepCosts,
    ⟨valid,kind,fit,_,arg,congrFun exactCode _⟩,?_⟩
  rintro ⟨i,b⟩ xi ge fn c e le m ⟨matchesEnv,_,_,ready,writable⟩
  obtain ⟨inRange,_,eval⟩ := arg.evaluate i
  exact bitUpdateStep ctx extras (size i) cert small ok ready writable
    arg.type_correct inRange (eval matchesEnv ge e m) xi fn c

end LeanC.Native.Resource
