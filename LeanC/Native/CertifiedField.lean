import LeanC.Native.FieldEvaluation
import LeanC.Native.CertifiedExpression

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
    {ce : composite_env} {out : Selection × expr} {r : FieldRead}

/-- Only the local binding, registered layout and initialized bytes are
required at entry. Neither a Clight evaluation nor an inferred result is
a premise. The same local may have been modified since allocation. -/
def InitializedAt (slot : Nat) (first : Selection) (ce : composite_env) (a : expr)
    (r : FieldRead) (raw : Int) (ge : genv) (e : env) (m : mem)
    (b : block) (off : Int) (bf : bitfield) : Prop :=
  ge.genv_cenv = ce ∧ rawRange r raw ∧
    PTree.get (tempId slot) e = some (b, annotation first) ∧
    coordinates ce a = some (off,bf) ∧
    Mem.load (readChunk r) m b (zOfInt off) = some (carrier r raw)

def Initialized (slot : Nat) (first : Selection) (ce : composite_env) (a : expr)
    (r : FieldRead) (raw : Int) (ge : genv) (e : env) (m : mem) : Prop :=
  ∃ b off bf, InitializedAt slot first ce a r raw ge e m b off bf

/-- Construct an entry state from an ordinary Clight frame allocation
and a single store, for every in-range initial carrier value. -/
theorem initialize_writable_field (cert : PathCorrect base source path u' tag v ds ce out)
    (small : FitsPointer ce (annotation (root u' tag v ds))) (ok : readable out.1 = some r)
    {ge : genv} {initial m : mem} {e : env} {vars : List (ident × Ctypes.type)} {n : Nat}
    (envEq : ge.genv_cenv = ce) (run : alloc_variables ge empty_env initial vars e m)
    (unique : (vars.map Prod.fst).Nodup)
    (slot : vars[n]? = some (tempId base.toNat, annotation (root u' tag v ds)))
    {raw : Int} (init : rawRange r raw) :
    ∃ off bf after, coordinates ce out.2 = some (off,bf) ∧
      Mem.store (readChunk r) m (frameBlock initial.nextblock n) (zOfInt off) (carrier r raw) = some after ∧
      InitializedAt base.toNat (root u' tag v ds) ce out.2 r raw ge e after (frameBlock initial.nextblock n) off bf ∧
      Mem.valid_access after (readChunk r) (frameBlock initial.nextblock n) (zOfInt off) .Writable := by
  obtain ⟨_, _, off, bf, live⟩ := cert.live envEq small run unique slot
  obtain ⟨after, stored, valid, loaded⟩ := live.initialize ok init
  have measured := live.measured
  rw [envEq] at measured
  exact ⟨off, bf, after, measured, stored, ⟨envEq, init,
    (allocated_local run unique slot).1, measured, loaded⟩, valid.access ok .Writable⟩

theorem initialize_field (cert : PathCorrect base source path u' tag v ds ce out)
    (small : FitsPointer ce (annotation (root u' tag v ds))) (ok : readable out.1 = some r)
    {ge : genv} {initial m : mem} {e : env} {vars : List (ident × Ctypes.type)} {n : Nat}
    (envEq : ge.genv_cenv = ce) (run : alloc_variables ge empty_env initial vars e m)
    (unique : (vars.map Prod.fst).Nodup)
    (slot : vars[n]? = some (tempId base.toNat, annotation (root u' tag v ds)))
    {raw : Int} (init : rawRange r raw) :
    ∃ off bf after, coordinates ce out.2 = some (off,bf) ∧
      Mem.store (readChunk r) m (frameBlock initial.nextblock n) (zOfInt off) (carrier r raw) = some after ∧
      Initialized base.toNat (root u' tag v ds) ce out.2 r raw ge e after := by
  obtain ⟨off, bf, after, coord, store, ready, _⟩ :=
    initialize_writable_field cert small ok envEq run unique slot init
  exact ⟨off, bf, after, coord, store, _, off, bf, ready⟩

def fieldPost (ce : composite_env) (a : expr) (r : FieldRead) (raw : Int) (dst : ident)
    (le : temp_env) (m : mem) : Post :=
  fun tr le' m' => tr = E0 ∧ m' = m ∧ ∃ off bf z,
    coordinates ce a = some (off,bf) ∧ readFieldValue r (positionOf bf) raw = some z ∧
    scalarRange (resultOfRead r) z ∧ le' = PTree.set dst (scalarDatum (resultOfRead r) z) le ∧
    (PTree.get dst le').bind (readBack (resultOfRead r)) = some z

/-- Each supported field read is a single pure assignment on x86-64
Clight. The frame and initialized carrier already exist at entry. -/
def certifyFieldReadIn {Input : Type w} (ctx : ScopedDraft scope) (resources : CExpr.ResourceProof ctx source)
    (extras : Rules ctx.rs)
    [SupportsPure extras ctx.store] (size : Input → Nat) (raw : Input → Int)
    (cert : PathCorrect base source path u' tag v ds ce out) (dst : ident)
    (small : FitsPointer ce (annotation (root u' tag v ds)))
    (ok : readable out.1 = some r := by rfl) :
    Certified ctx extras source
      (fun src code => PathCorrect base src path u' tag v ds ce out ∧ readable out.1 = some r ∧
        FitsPointer ce (annotation (root u' tag v ds)) ∧ code = .Sset dst out.2)
      size
      (fun i _ ge e _ m => Initialized base.toNat (root u' tag v ds) ce out.2 r (raw i) ge e m)
      (fun i le m => fieldPost ce out.2 r (raw i) dst le m) := by
  refine ⟨resources.transfer rfl, .Sset dst out.2, pureCosts, ⟨cert, ok, small, rfl⟩, ?_⟩
  intro i xi ge fn k e le m pre
  obtain ⟨b, off, bf, envEq, init, binding, coords, load⟩ := pre
  obtain ⟨x, bits, slice, fits, range, measured, loc⟩ := cert.exact ge envEq
  rw [envEq] at measured
  obtain ⟨rfl,rfl⟩ := Prod.mk.inj (Option.some.inj (coords.symm.trans measured))
  rw [← envEq] at small
  obtain ⟨z, result, inRange, value⟩ := read_at slice fits (range.unsigned small)
    (fun le => loc binding le m) cert.targetType ok init load
  apply Total.weaken (include_context (ctx := ctx) (extras := extras)
    (value_resources (value le) (size i) xi fn dst k))
  intro xs last h
  refine ⟨⟨_, _, h.1.result, h.1.silent, rfl, _, _, z, coords, result, inRange, rfl, ?_⟩, h.2⟩
  erw [PTree.gss, Option.bind_some]
  exact read_back inRange

end LeanC.Native.Resource
