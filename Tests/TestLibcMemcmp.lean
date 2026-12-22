import Tests.TestLibcDifference
import Tests.TestLibcCompare
import LeanC.Native.LibraryExport
import LeanC.Native.PointerReturn
import LeanC.Native.HeapCallStore
import LeanC.Native.Traversal

namespace LeanC.LibcMemcmp
open LeanC LeanC.BoundedScan LeanC.Clight LeanC.Clight.IntegerModel
open LeanC.Native LeanC.Native.Heap LeanC.Native.Aggregate LeanC.Native.Parameters
open LeanC.Native.Resource LeanC.Native.IntegerCall
open LeanC.LibcDifference LeanC.LibcScan LeanC.LibcCompare
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.AST (ident cc_default)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {ctx : Nat → ScopedDraft LibcLimits.pairSlots}

def linked (paid : Ready ctx) := functionImage (definition paid) symbol Pointer.callLayouts

variable {n : Nat} {xs ys : Bytes n} {h : CHeap scalarTarget} {w : Contents}
    {count count' : Int} {a : CDynamicMemoryBlock h ⟨byte,count⟩}
    {b : CDynamicMemoryBlock h ⟨byte,count'⟩} {start off : Nat}
    {ge : genv} {e : env} {ids : Blocks} {m : mem}

open CompCert4Lean.Common.Globalenvs CompCert4Lean.Lib.Maps

/-- The selected library image must realize every consistent partial
heap, including inputs whose slices refer to the same allocation. -/
def Covered (p : program) :=
  ∃ initial, Genv.init_mem (Static.image p) = some initial ∧
    ∀ {h : CHeap scalarTarget} {w : Contents}, ValidContents h w →
      ∃ m, let ids := frameBlock initial.nextblock
           Realizes h ids m ∧ Agrees h w ids m

structure Implements (ctx : Nat → ScopedDraft LibcLimits.pairSlots) (p : program) : Prop where
  admitted : Ready ctx
  exactCode : p = linked admitted
  checked : checkedImport p symbol prototype = some (definition admitted)
  covered : Covered p
  invocation : ∀ {n : Nat} {xs ys : Bytes n} {h : CHeap scalarTarget} {w : Contents}
    {count count' : Int} {a : CDynamicMemoryBlock h ⟨byte,count⟩}
    {b : CDynamicMemoryBlock h ⟨byte,count'⟩} {start off : Nat} {ids : Blocks} {m : mem},
    ValidContents h w → Slice w a start xs → Slice w b off ys → Realizes h ids m → Agrees h w ids m →
    ∀ xi, Returns standard calleeCost n xi (globalenv p) (.Internal (definition admitted))
      (arguments (ids a.id) (ids b.id) start off n) m (result xs ys m)

def deliver (paid : Ready ctx) : {p : program // Implements ctx p} := by
  refine ⟨linked paid,paid,rfl,?_,?_,?_⟩
  · apply (checkedImport_iff (by change [symbol].Nodup; simp)).mpr
    exact ⟨.head _,.head _,rfl⟩
  · obtain ⟨initial,init⟩ := function_initialized (definition paid) symbol Pointer.callLayouts
    exact ⟨initial,init,fun ok =>
      (contents_iff (Volatile.symbols (globalenv (linked paid))) initial).mp ok⟩
  · intro n xs ys h w count count' a b start off ids m ok sa sb world agree xi
    exact returns paid ok sa sb world agree xi _

theorem delivery_iff : (∃ p, Implements ctx p) ↔ Ready ctx :=
  ⟨fun ⟨_,ok⟩ => ok.admitted,fun paid => ⟨_,(deliver paid).property⟩⟩

/-- Use the same checked definition in an actual call statement. -/
theorem invoke {p : program} (lib : Implements ctx p) (ok : ValidContents h w)
    (sa : Slice w a start xs) (sb : Slice w b off ys)
    (world : Realizes h ids m) (agree : Agrees h w ids m)
    {le : temp_env} {args : List expr} (visible : PTree.get symbol e = none)
    (actual : ExactArgs (globalenv p) e le m args [voidPtr,voidPtr,intType .u64]
      (arguments (ids a.id) (ids b.id) start off n))
    (xi : ExternalCalls) (caller : function) (k : cont) (dst : ident) :
    Resource.Executes standard (invocationCost standard pureCosts calleeCost) n xi (globalenv p)
      caller k e le m (callCode (some dst) symbol [voidPtr,voidPtr,intType .u64] (intType .s32) args)
      (fun tr out after => ∃ v, out = PTree.set dst v le ∧ result xs ys m tr v after) := by
  have unique : ((Static.image p).prog_defs.map Prod.fst).Nodup := by
    rw [lib.exactCode]
    change [symbol].Nodup
    simp
  exact Resource.Executes.call (standard_tick _)
    (checkedImport_resolves unique lib.checked visible) actual
    (lib.invocation ok sa sb world agree xi) (fun _ _ _ done => ⟨_,rfl,done⟩)

end LeanC.LibcMemcmp
