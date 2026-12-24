import Tests.TestSearchAgreement
import Tests.TestRegisteredSearch
import LeanC.Native.LibraryBinding

/-! Directly forward the three bound parameters of a search caller.
All client inputs enter through the Clight argument list. The same
frame proof works for a null test or a guarded read of the result. -/
namespace Tests.LocalSearch
open LeanC LeanC.Contracts LeanC.LibcScan LeanC.Native.Heap
open Tests.LibcRegister Tests.CountedSubstitution
open LeanC.Native LeanC.Native.Resource LeanC.Native.Parameters LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.IntegerModel
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Lib.Maps
open CompCert4Lean.Common.Globalenvs CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {n start time space cap : Nat} {h : CHeap scalarTarget} {count needle : Int}
    {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩} {xs : Bytes n} {w : Contents}
    {frame : Arguments.Frame} {ok : ValidContents h w} {a : LibcDifference.Slice w ref start xs}
    {ids : Blocks} {initial : mem} {ge : genv}

/-- Reusing the callee's exact parameter names would shadow its symbol
in the caller. The third binding is stored at the search identifier. -/
theorem shadowed {e : env} {m next : mem} {b : CompCert4Lean.Common.Values.block}
    (arg : InRange .s32 needle) (size : InRange .u64 n)
    (bound : Bound ge e (LibcFunction.bindings b start arg size) m next) :
    PTree.get (key searchSite) e ≠ none := by
  let countArg := Binding.mk LibcFunction.extentId (.integer (.fixed .u64)) n size
  obtain ⟨_,found,_⟩ := bound.reads countArg (.tail _ (.tail _ (.head _)))
  intro absent
  cases absent.symm.trans found

open LeanC.LocalBinding (PointerUse)

theorem library (use : PointerUse) : (program use).LibraryRegistry := by
  refine ⟨registered use,?_,rfl,?_⟩
  · intro f member
    change f ∈ [compareDecl,searchDecl,definition use] at member
    simp only [List.mem_cons,List.not_mem_nil,or_false] at member
    rcases member with rfl | rfl | rfl <;> exact True.intro
  · intro m member
    change m ∈ [⟨[compareDecl],[]⟩,⟨[searchDecl],[]⟩,⟨[definition use],[]⟩] at member
    simp only [List.mem_cons,List.not_mem_nil,or_false] at member
    rcases member with rfl | rfl | rfl <;> rfl

def callerId := Static.poolId 0 (programFuncs declarations).length
abbrev callerType := LocalBinding.Pointer.prototype
abbrev result := SearchBinding.result

/-- All three functions come from registered definitions, in source order.
Changing the consumer retains the two library implementations. -/
theorem imageExports (use : PointerUse) :
    let p := (library use).linked
    (Static.image p).prog_defs.map Prod.fst = [key compareSite,key searchSite,callerId] ∧
    ((Static.image p).prog_defs.map Prod.fst).Nodup ∧
    checkedImport p (key compareSite) LibcMemcmp.prototype =
        some (LibcMemcmp.definition LibcDifference.ready) ∧
    checkedImport p (key searchSite) LibcFunction.prototype =
        some (LibcFunction.definition LibcFunction.ready) ∧
    checkedImport p callerId callerType = some ((pointer use).lower (prepared use)) := by
  have cmp : programFindFunc (program use) 0 = some compareDecl := rfl
  refine ⟨?_,(library use).distinct,(library use).exported cmp,
    (library use).pointerExports _ (prepared use) (found use)⟩
  change (List.ofFn (fun i : Fin 3 => (Static.poolId 0 i, _))).map Prod.fst = _
  simp only [List.map_ofFn,Function.comp_def]
  decide +kernel

/-- Resolve both ends of the call in a single initialized image. For each
valid source heap the coverage proof supplies actual memory. No prepared
temporary environment or target premises are required from the client. -/
theorem Checked.linkedEntry (c : Checked ok a frame needle time space cap) :
    let p := (library .readByte).linked
    ∃ first m fn, Genv.init_mem (Static.image p) = some first ∧
      checkedImport p callerId callerType = some fn ∧
      let ids := frameBlock first.nextblock
      Realizes h ids m ∧ Agrees h w ids m ∧
      ∃ z reads, eval w ref start xs needle = some (z,reads) ∧
        ∃ visits : List Nat, visits.length ≤ n ∧
          Contracts.GuardedRead.runs w ref start xs needle SearchBudget.slot
            ⟨(),needle,z,needle,visits,reads⟩ ∧
          ∀ xi : ExternalCalls,
            Returns standard (Resource.costs ⟨fun i => 6*i+17⟩ ⟨fun _ => 40⟩ CResource.zero)
              n xi (globalenv p) (.Internal fn) (LibcFunction.arguments (ids ref.id) start n needle)
              m (result m z) := by
  obtain ⟨_,first,m,fn,init,exported,_,world,agree,z,visits,reads,run,_,history,returns⟩ :=
    (library .readByte).pointerAt _ (prepared .readByte) (found .readByte) ok a
      c.invocation.arguments.needle
  exact ⟨first,m,fn,init,exported,world,agree,z,reads,c.eval_iff.mpr ⟨visits,run⟩,
    visits,history.1,run,returns⟩

theorem nullLinkedEntry (u : SearchUse ok a frame needle) :
    let p := (library .isNull).linked
    ∃ first m fn, Genv.init_mem (Static.image p) = some first ∧
      checkedImport p callerId callerType = some fn ∧
      let ids := frameBlock first.nextblock
      Realizes h ids m ∧ Agrees h w ids m ∧
      ∃ visits : List Nat, visits.length ≤ n ∧
        nullRuns ref start xs needle ⟨(),needle,nullEval xs needle,needle,visits⟩ ∧
        ∀ xi : ExternalCalls,
          Returns standard (Resource.costs ⟨fun i => 6*i+16⟩ ⟨fun _ => 40⟩ CResource.zero)
            n xi (globalenv p) (.Internal fn) (LibcFunction.arguments (ids ref.id) start n needle)
            m (result m (nullEval xs needle)) := by
  obtain ⟨_,first,m,fn,init,exported,_,world,agree,z,visits,reads,run,post,history,returns⟩ :=
    (library .isNull).pointerAt _ (prepared .isNull) (found .isNull) ok a u.arguments.needle
  have same : z = nullEval xs needle := post.1
  subst z
  exact ⟨first,m,fn,init,exported,world,agree,visits,history.1,(nullSame.mp run).1,returns⟩

end Tests.LocalSearch
