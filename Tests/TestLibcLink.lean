import Tests.TestLibcLinkSource
import LeanC.Library
import LeanC.Native.StaticConstruction

namespace LeanC.Tests.LibcLink
open Clight
variable {f : CFunc.{u}}

section Native
open Native CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight

open CompCert4Lean.Common.AST (cc_default)

private theorem parameterSignature (h : f.ReturnsScalar) (ps : f.ParameterBody) :
    ∃ (ds : List ScalarDecl) (d : ScalarDecl), type_of_fundef (.Internal h.function) =
      .Tfunction (ds.map scalarExprType) (scalarExprType d) cc_default := by
  obtain ⟨ks,_,_,d,_,_,b,ready,rfl⟩ := ps
  refine ⟨ks.map IntegerCall.fixedDecl,d,?_⟩
  rw [CFunc.ReturnsScalar.scalar_eq b ready,List.map_map]
  exact IntegerCall.delivered_signature b ready

private theorem loweredSignature (h : f.ReturnsScalar) :
    ∃ (ds : List ScalarDecl) (d : ScalarDecl), type_of_fundef (.Internal h.function) =
      .Tfunction (ds.map scalarExprType) (scalarExprType d) cc_default := by
  cases f with
  | @withBody _ _ ts _ _ _ body =>
    cases ts with
    | nil => exact ⟨[],body.decl,body.closedSignature⟩
    | cons => exact parameterSignature h h
  | withBinding body proof =>
    cases proof with
    | scalar b ready => exact ⟨b.ds,.integer (.fixed .s32),b.signature ready⟩
    | pointer | continued => exact False.elim h
  | @withParameters ds _ _ d _ _ b ready =>
    exact ⟨ds,d,(IntegerCall.deliverParameters b ready).property.signature⟩
  | withCall b path => exact ⟨[],b.decl,path.fnSignature⟩
  | @withComputed _ _ _ d _ _ _ ready => exact ⟨[],d,ready.signature⟩
  | _ => contradiction

/-- The obstruction is observable in the delivered Clight program.
Neither the result nor any formal can have pointer type in the scalar
registry. This also excludes routines returning integers over buffers. -/
theorem noPointers {p : CProgram.{u}} (h : p.ScalarRegistry) {id} {fn : function}
    (used : (id,.Gfun (.Internal fn)) ∈ (Static.image h.linked).prog_defs)
    (target : Ctypes.type) (attr : Ctypes.attr) :
    fn.fn_return ≠ .Tpointer target attr ∧
    .Tpointer target attr ∉ Ctypes.type_of_params fn.fn_params := by
  change (id,.Gfun (.Internal fn)) ∈ h.definitions at used
  obtain ⟨j,eq⟩ := List.mem_ofFn.mp used
  cases eq
  obtain ⟨ds,d,sig⟩ := loweredSignature (h.bodies _ (List.get_mem (programFuncs p) j))
  have scalar (a : ScalarDecl) : scalarExprType a ≠ .Tpointer target attr := by
    cases a with
    | integer k => rw [scalarExprType]; cases k.kind <;> intro e <;> contradiction
    | floating fmt => cases fmt <;> intro e <;> contradiction
  unfold type_of_fundef type_of_function at sig
  injection sig with args ret
  rw [args,ret]
  refine ⟨scalar d,fun member => ?_⟩
  obtain ⟨a,_,same⟩ := List.mem_map.mp member
  exact scalar a same

end Native
end LeanC.Tests.LibcLink
