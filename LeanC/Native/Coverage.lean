import LeanC.Native.Construction
import LeanC.Native.FloatControl
import LeanC.Native.Main

/-!
A coverage proof must produce a matching state for every input in an
inhabited source domain. Delivery retains the original entry predicate
and the guarantees for every satisfying state.
-/
namespace LeanC
open Clight Native Native.Resource
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope : List Type} {I : Type u} {ctx : ScopedDraft scope}

namespace Native.Resource.Certified
variable {extras : Rules ctx.rs} {size : I → Nat}
    {α : Type} [IsCType α] {source : CExpr (ScopedDraft scope) α}
    {correct : CExpr (ScopedDraft scope) α → statement → Prop}
    {pre : Entry I} {post : I → temp_env → mem → Post}
    {write : Option (StoreRhs scope)}

/-- Keep proof-only indices out of executable data. The certificate
provides the original semantics and the execution proof for these exact
structurally computed fields. -/
def fromProof
    (code : statement) (bounds : RStore [StepCost, Storage])
    (proof : ∃ c : Certified ctx extras source correct size pre post write,
      c.code = code ∧ c.bounds = bounds) :
    Certified ctx extras source correct size pre post write where
  code := code
  bounds := bounds
  resources := by obtain ⟨c,_⟩ := proof; exact c.resources
  original := by obtain ⟨c,rfl,_⟩ := proof; exact c.original
  execute := by obtain ⟨c,rfl,rfl⟩ := proof; exact c.execute

/-- Fix state witnesses computed by the library independently of the
client. Keep the same source, code, execution law and costs. -/
def atInputs {J : Type v} (c : Certified ctx extras source correct size pre post write)
    (inputs : J → I) :
    Certified ctx extras source correct (fun j => size (inputs j))
      (fun j => pre (inputs j)) (fun j => post (inputs j)) write :=
  ⟨c.resources,c.code,c.bounds,c.original,fun j => c.execute (inputs j)⟩

/-- Express a lowering's postcondition in the client's source terms.
All execution bounds, context obligations and entry states remain intact. -/
def mapPost (c : Certified ctx extras source correct size pre post write)
    (next : I → temp_env → mem → Post)
    (implies : ∀ i le m tr after final, post i le m tr after final → next i le m tr after final) :
    Certified ctx extras source correct size pre next write where
  code := c.code
  bounds := c.bounds
  resources := c.resources
  original := c.original
  execute := by
    intro i xi ge fn k e le m ready
    apply Total.weaken (c.execute i xi ge fn k e le m ready)
    rintro xs last ⟨⟨after,final,eq,h⟩,limits⟩
    exact ⟨⟨after,final,eq,implies i le m _ after final h⟩,limits⟩

structure Covered (_c : Certified ctx extras source correct size pre post write) : Prop where
  domain : Nonempty I
  initialized : ∀ i, ∃ xi ge e le m, pre i xi ge e le m

variable {c : Certified ctx extras source correct size pre post write}

/-- Recover the precise entry predicate of a derived certificate. -/
abbrev entry (_c : Certified ctx extras source correct size pre post write) : Entry I := pre

def Covered.deliver (h : c.Covered) :=
  c.deliver pre h.initialized (fun _ _ _ _ _ _ ready => ready)

theorem Covered.exact (h : c.Covered) : h.deliver.val = c.code := rfl

end Native.Resource.Certified

/-- One witness suffices for existence. The execution proof quantifies
over every environment and memory satisfying the entry predicate. -/
private def emptyGlobals : genv :=
  globalenv ⟨[],[],tempId 0,[],PTree.empty _,rfl⟩

variable {bindings : I → IntegerBindings} {result : I → Int}

theorem CExpr.DefinedI32.covered {a : CExpr (ScopedDraft scope) CInt32Type}
    {inputs : I → I32Bindings (ScopedDraft scope)}
    (h : a.DefinedI32 ctx inputs result) (size : I → Nat)
    (extras : Rules ctx.rs) [SupportsPure extras ctx.store] :
    (h.assign (tempId scope.length) size extras).Covered := by
  refine ⟨h.domain,?_⟩
  intro i
  obtain ⟨le,init⟩ := CExpr.DefinedI32.initialized (inputs i)
  exact ⟨Main.noProviders,emptyGlobals,empty_env,le,Mem.empty,init⟩

theorem Clight.CheckedScalarExpr.Prepared.covered
    {d : ScalarDecl} {value : I → d.Value}
    {a : CheckedScalarExpr (ScopedDraft scope) bindings d value .x86_64}
    (h : CheckedScalarExpr.Prepared ctx a) (size : I → Nat)
    (extras : Rules ctx.rs) [SupportsPure extras ctx.store] :
    (h.assign size extras).Covered :=
  ⟨h.domain,fun i =>
    ⟨Main.noProviders,emptyGlobals,empty_env,_,Mem.empty,(bindings i).initialized scope⟩⟩

theorem Native.Control.Prepared.covered
    {sz sg} {a : CExpr (ScopedDraft scope) (CIntType sz sg)} {tree : Control a}
    (h : Control.Prepared ctx tree bindings result) (size : I → Nat)
    (extras : Rules ctx.rs) [SupportsPure extras ctx.store] :
    (h.assign size extras).Covered :=
  ⟨h.domain,fun i =>
    ⟨Main.noProviders,emptyGlobals,empty_env,_,Mem.empty,(bindings i).initialized scope⟩⟩

theorem FloatControl.Prepared.covered {fmt : BinaryFloatFormat}
    {a : CExpr (ScopedDraft scope) (CFloatType fmt.size)} {tree : FloatControl fmt a}
    {value : I → FloatModel.FloatObservation}
    (h : FloatControl.Prepared ctx tree bindings value) (size : I → Nat)
    (extras : Rules ctx.rs) [SupportsPure extras ctx.store] :
    (h.assign size extras).Covered :=
  ⟨h.domain,fun i =>
    ⟨Main.noProviders,emptyGlobals,empty_env,_,Mem.empty,(bindings i).initialized scope⟩⟩

end LeanC
