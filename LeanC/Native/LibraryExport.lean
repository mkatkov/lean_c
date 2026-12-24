import LeanC.Library
import LeanC.Native.StaticConstruction

/-!
Can a client recover an actual library definition with the complete
Clight type that its call requires? CompCert's external-to-internal
link accepts a definition without comparing these types. Resolve the
public symbol in the delivered program and check the full declaration.
The caller supplies the identifier mapping. No spelling or source-level
qualifier information is inferred from a Clight type.
-/
namespace LeanC
open Native Native.Static Native.Resource
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.AST (ident cc_default prog_defmap prog_defmap_norepet in_prog_defmap)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

namespace Native

/-- Return the original definition at the public identifier if its full
type matches. The ordinary program map determines the selected binding. -/
def checkedImport (p : program) (id : ident) (expected : Ctypes.type) : Option function :=
  if id ∈ p.prog_public then
    match PTree.get id (prog_defmap (image p)) with
    | some (.Gfun (.Internal fn)) =>
      match Ctypes.type_eq (type_of_function fn) expected with
      | .left _ => some fn
      | .right _ => none
    | _ => none
  else none

variable {p : program} {id : ident} {ty : Ctypes.type} {fn : function}

theorem checkedImport_map_iff :
    checkedImport p id ty = some fn ↔
      id ∈ p.prog_public ∧
      PTree.get id (prog_defmap (image p)) = some (.Gfun (.Internal fn)) ∧
      type_of_fundef (.Internal fn) = ty := by
  unfold checkedImport
  constructor
  · split
    · rename_i visible
      split
      · rename_i impl found
        split
        · rename_i same _
          rintro eq
          cases eq
          exact ⟨visible,found,same⟩
        · intro eq; cases eq
      · intro eq; cases eq
    · intro eq; cases eq
  · rintro ⟨visible,found,same⟩
    simp only [ite_eq_left visible,found]
    split
    · rfl
    · rename_i diff _
      exact False.elim (diff same)

theorem checkedImport_iff (unique : ((image p).prog_defs.map Prod.fst).Nodup) :
    checkedImport p id ty = some fn ↔
      id ∈ p.prog_public ∧ (id,.Gfun (.Internal fn)) ∈ (image p).prog_defs ∧
      type_of_fundef (.Internal fn) = ty := by
  rw [checkedImport_map_iff]
  exact and_congr_right fun _ => and_congr_left fun _ =>
    ⟨in_prog_defmap _ _ _ _ _, prog_defmap_norepet _ _ _ _ _ (Parameters.norepet unique)⟩

/-- A valid binding admits exactly one full type. A mismatched request
fails even if the target ABI forgets the differing component. -/
theorem checkedImport_mismatch {other : Ctypes.type}
    (accepted : checkedImport p id ty = some fn) (diff : ty ≠ other) :
    checkedImport p id other = none := by
  obtain ⟨_,found,sig⟩ := checkedImport_map_iff.mp accepted
  apply Option.eq_none_iff_forall_ne_some.mpr
  intro g alt
  obtain ⟨_,also,otherSig⟩ := checkedImport_map_iff.mp alt
  rw [found] at also
  cases also
  exact diff (sig.symm.trans otherSig)

/-- At a resolved symbol the ordinary CompCert link must return exactly
the installed function, and the linked type must still be the one on
the client declaration. Use the same calling convention in both. -/
theorem checkedImport_link_iff
    (unique : ((image p).prog_defs.map Prod.fst).Nodup)
    (name : CompCert4Lean.Foundation.RocqString.Rocq.Coq.Strings.String.string)
    (args : List Ctypes.type) (ret : Ctypes.type)
    (cc : CompCert4Lean.Common.AST.calling_convention) :
    let abi := Ctypes.signature_of_type args ret cc
    let decl : fundef := .External (.EF_external name abi) args ret cc
    checkedImport p id (type_of_fundef decl) = some fn ↔
      id ∈ p.prog_public ∧ (id,.Gfun (.Internal fn)) ∈ (image p).prog_defs ∧
      Ctypes.link_fundef decl (.Internal fn) = some (.Internal fn) ∧
      type_of_fundef (.Internal fn) = type_of_fundef decl := by
  intro abi decl
  rw [checkedImport_iff unique, and_iff_right (show
    Ctypes.link_fundef decl (.Internal fn) = some (.Internal fn) from rfl)]

/-- A visible checked definition supplies the linking premise for
both the call step and the resource-aware invocation rule. -/
theorem checkedImport_resolves {tys ret e}
    (unique : ((image p).prog_defs.map Prod.fst).Nodup)
    (accepted : checkedImport p id (.Tfunction tys ret cc_default) = some fn)
    (visible : PTree.get id e = none) :
    Resolves (globalenv p) e id (.Internal fn) tys ret := by
  obtain ⟨_,here,sig⟩ := (checkedImport_iff unique).mp accepted
  exact ⟨sig,visible,(resolvesFunction unique here sig).2.2⟩

/-- Exact call entry, including the continuation, under the usual
no-shadowing condition. Argument evaluation must supply its own proof. -/
theorem checkedImport_entry {tys ret e le m args values}
    (unique : ((image p).prog_defs.map Prod.fst).Nodup)
    (accepted : checkedImport p id (.Tfunction tys ret cc_default) = some fn)
    (visible : PTree.get id e = none)
    (actual : ExactArgs (globalenv p) e le m args tys values)
    (xi : ExternalCalls) caller k dst tr next :
    step1 xi (globalenv p) (.State caller (callCode dst id tys ret args) k e le m) tr next ↔
      tr = E0 ∧ next = .Callstate (.Internal fn) values (.Kcall dst caller e le k) m := by
  exact resolved_entry (checkedImport_resolves unique accepted visible) actual xi caller k dst tr next

end Native

namespace CProgram.ScalarRegistry

variable {p lib : CProgram.{u}} {ty : Ctypes.type} {fn : function} {slot : Nat}

/-- Exact recovery characterizes every request, including missing slots
and changes of the complete type. The selected source definition supplies
the implementation, independently of the declaration being checked. -/
theorem checkedImport_slot_iff (h : p.ScalarRegistry) :
    checkedImport h.linked (poolId 0 slot) ty = some fn ↔
      (∃ (f : CFunc.{u}) (impl : f.ReturnsScalar),
        programFindFunc p slot = some f ∧ impl.function = fn) ∧
      type_of_fundef (.Internal fn) = ty := by
  erw [checkedImport_iff h.distinct]
  constructor
  · rintro ⟨_,here,sig⟩
    change (poolId 0 slot,.Gfun (.Internal fn)) ∈ h.definitions at here
    obtain ⟨j,eq⟩ := List.mem_ofFn.mp here
    have key := poolId_injective (congrArg Prod.fst eq)
    have same := congrArg Prod.snd eq
    subst slot
    refine ⟨⟨_,h.bodies _ (List.get_mem (programFuncs p) j),?_,?_⟩,sig⟩
    · exact List.getElem?_eq_getElem j.isLt
    · exact Ctypes.fundef.Internal.inj (CompCert4Lean.Common.AST.globdef.Gfun.inj same)
  · rintro ⟨⟨f,impl,found,rfl⟩,sig⟩
    have here := h.atSlot found
    exact ⟨List.mem_map_of_mem (f := Prod.fst) here,here,sig⟩

open LeanC.Clight Native.IntegerCall in
/-- Prepared return types supply all parameter and result evidence.
Importing retrieves exactly the function covered by the frame proof. -/
theorem checkedImport_return (h : p.ScalarRegistry)
    {I : Type u} {d : ScalarDecl} {out : I → d.Value}
    {K : Type} {decl : K → ScalarDecl} {keys : List K}
    {values : I → (j : Fin keys.length) → (decl (keys.get j)).Input} {term}
    (callee : PreparedReturn decl keys values d out term)
    (found : programFindFunc p slot = some callee.definition) :
    checkedImport h.linked (poolId 0 slot)
      (.Tfunction (keys.map fun k => scalarExprType (decl k)) (scalarExprType d) cc_default) =
      some callee.fn :=
  (h.checkedImport_slot_iff).mpr
    ⟨⟨_,h.bodies _ (List.mem_of_getElem? found),found,registeredReturn callee _⟩,callee.signature⟩

section Binding
open LeanC.Clight LeanC.Native.Parameters LeanC.Native.Aggregate
open CompCert4Lean.Common.Memory

/-- The source binding and its exact preparation select the implementation
at this position. Arguments and result use the caller's prototype. -/
theorem checkedImport_binding (h : p.ScalarRegistry) (b : CFunc.BoundCall.{u})
    {ctx} (ready : b.Prepared ctx)
    (found : programFindFunc p slot = some (.withBinding b.body (.scalar b ready))) :
    checkedImport h.linked (poolId 0 slot)
      (.Tfunction (b.ds.map scalarExprType) (intType .s32) cc_default) = some (b.lower ready) :=
  h.checkedImport_slot_iff.mpr
    ⟨⟨_,h.bodies _ (List.mem_of_getElem? found),found,rfl⟩,(b.lowering ready).signature⟩

/-- Resolve both the caller and its imported provider in the registry
containing this binding. The source lookup supplies all linking premises.
The actual input, result and frame bound come from the same checked body. -/
theorem bindingAt (h : p.ScalarRegistry) (b : CFunc.BoundCall.{u})
    {ctx} (ready : b.Prepared ctx)
    (found : programFindFunc p slot = some (.withBinding b.body (.scalar b ready))) :
    let ge := globalenv h.linked
    Resolves ge empty_env (poolId 0 slot) (.Internal (b.lower ready))
      (b.ds.map scalarExprType) (intType .s32) ∧
    b.Links ge ∧
    ∀ i, b.spec.ensures (b.inputs i) () (b.value i) () ∧ ∀ initial xi n,
      Returns standard b.cost n xi ge (.Internal (b.lower ready))
        (actuals (frameBindings id (b.inputs i) 0)) initial (fun tr v final =>
          tr = E0 ∧ v = intValue .s32 (b.value i) ∧
          Mem.unchanged_on (fun p _ => Mem.valid_block initial p) initial final) := by
  have provider : programFindFunc p b.ref.toNat = some (.withParameters b.provider b.ready) :=
    (CFunc.Binding.scalar_links (programFindFunc p) b ready).mp
      (h.spec.linked _ (List.mem_of_getElem? found))
  have link : b.Links (globalenv h.linked) :=
    h.resolveReturn (.scalar b.provider b.ready) b.ref.toNat provider
  exact ⟨checkedImport_resolves h.distinct (h.checkedImport_binding b ready found) (PTree.gempty _ _),
    link,fun i => ⟨ready.correct.ensures _ ⟨i,rfl⟩,(b.lowering ready).runs _ link i⟩⟩

end Binding

/-- Shifting an imported slot in an admitted composition preserves
success, failure and the exact returned definition. Existing calls
inside the definition keep their original slots. -/
theorem checkedImport_library (source : lib.ScalarRegistry)
    (joined : (p.appendLibrary lib).ScalarRegistry) (i : Nat) (expected : Ctypes.type) :
    checkedImport joined.linked (poolId 0 ((programFuncs p).length + i)) expected =
      checkedImport source.linked (poolId 0 i) expected := by
  apply Option.ext
  intro f
  simp only [checkedImport_slot_iff,library_lookup]

end CProgram.ScalarRegistry
end LeanC
