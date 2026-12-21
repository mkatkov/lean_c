import Examples.NativeScalar

/-! Temporary layout is internal to each computed function. Check what
pointwise equality buys for a delivered registry, including helpers and
definitions that do not use the scalar expression emitter. -/
namespace TestLayoutPreservation
open LeanC LeanC.Clight LeanC.Native LeanC.Native.Static
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.AST (ident globdef)
open CompCert4Lean.Cfrontend

variable {p : CProgram.{u}} {slots} {ctx : ScopedDraft slots}
    {I : Type u} {x : I → Int} {e : CExpr (ScopedDraft slots) CInt32Type}
    {proof : CExpr.ComputesInt ctx .s32 x e} {ready : proof.Prepared}
    {registry : p.ScalarRegistry} {code : program}

/-- Retaining the metadata and replacing the definition list preserves
the entire implementation proof exactly when every slot still holds its
original function and no extra definitions were inserted. -/
theorem preserves_iff (checked : registry.ImplementsInteger ready code)
    (defs : List (ident × globdef fundef Ctypes.type)) :
    registry.ImplementsInteger ready {code with prog_defs := defs} ↔
      defs.length = (programFuncs p).length ∧
      ∀ j f (found : programFindFunc p j = some f),
        defs[j]? = some (poolId 0 j, .Gfun (.Internal
          (registry.bodies f (List.mem_of_getElem? found)).function)) := by
  have len : registry.definitions.length = (programFuncs p).length := List.length_ofFn
  constructor
  · intro replaced
    have same : defs = registry.definitions := congrArg Ctypes.program.prog_defs replaced.exactCode
    rw [same]
    exact ⟨len,fun _ _ found => registry.position found⟩
  · rintro ⟨size,atSlot⟩
    have same : defs = registry.definitions := by
      apply List.ext_getElem?
      intro j
      by_cases small : j < (programFuncs p).length
      · have found : programFindFunc p j = some _ := List.getElem?_eq_getElem small
        exact (atSlot _ _ found).trans (registry.position found).symm
      · rw [List.getElem?_eq_none (by omega),List.getElem?_eq_none (by omega)]
    have orig : defs = code.prog_defs := by rw [checked.exactCode]; exact same
    rw [orig]
    exact checked

/-- A computed slot can have any scalar result type, independently of
the signed entry. The local equality needed above is exactly equality
of the prepared Clight function, including its temporary declarations. -/
theorem computed_iff (checked : registry.ImplementsInteger ready code)
    {scope} {limits : ScopedDraft scope} {J : Type u} {d : ScalarDecl}
    {y : J → d.Value} {body : CExpr (ScopedDraft scope) d.type}
    {tree : CExpr.ComputesScalar limits d y body} {ok : tree.Prepared} {j : Nat}
    (found : programFindFunc p j = some (.withComputed tree ok)) (fn : function) :
    code.prog_defs[j]? = some (poolId 0 j,.Gfun (.Internal fn)) ↔ fn = ok.fn := by
  have current : code.prog_defs[j]? = some (poolId 0 j,.Gfun (.Internal ok.fn)) := by
    rw [checked.exactCode]
    exact registry.position found
  rw [current]
  constructor
  · intro eq
    exact (Ctypes.fundef.Internal.inj (globdef.Gfun.inj (Prod.mk.inj (Option.some.inj eq)).2)).symm
  · rintro rfl
    rfl

/-- Observe the destinations in textual order. Branches can write the
same join slot on mutually exclusive paths. -/
private def destinations : statement → Option (List ident)
  | .Sreturn _ => some []
  | .Sset dst _ | .Scall (some dst) _ _ => some [dst]
  | .Ssequence a b | .Sifthenelse _ a b => do
    return (← destinations a) ++ (← destinations b)
  | _ => none

private def layout (code : program) (slot count : Nat) (calls writes : List Nat) : Bool :=
  match code.prog_defs[slot]? with
  | some (id, .Gfun (.Internal fn)) =>
    id == poolId 0 slot &&
    fn.fn_temps.map Prod.fst == (List.range count).map tempId &&
    CExpr.ComputesScalar.directCalls fn.fn_body == some (calls.map (poolId 0)) &&
    destinations fn.fn_body == some (writes.map tempId)
  | _ => false

-- The mixed call uses a floating helper at slot 2 and three other
-- argument computations. Check both actual definitions in this image.
open Examples.NativeScalar.Registry.Floating.Mixed in
#guard layout delivered.val 2 2 [0,1] [0,1]
open Examples.NativeScalar.Registry.Floating.Mixed in
#guard layout delivered.val 4 5 [2,0,0,0,3] [0,1,2,3,4]

-- Two short circuits and a conditional occupy slots 2, 1 and 0.
-- The final call has one destination after the join.
open Examples.BodyAdmission.Registry.Stored.Arithmetic in
#guard layout controlled.val 5 10 [0,2,0,2,2,4,2] [3,4,5,2,2,2,1,6,1,1,7,0,8,0,9]

end TestLayoutPreservation
