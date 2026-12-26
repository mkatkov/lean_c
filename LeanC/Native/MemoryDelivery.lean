import LeanC.Native.MemoryLibrary
import LeanC.Native.RecordClientCalls

namespace LeanC.MemoryLibrary
open LeanC.Native LeanC.Native.Heap LeanC.Clight.IntegerModel
open LeanC.LibcBuffer (byte)
open LeanC.LibcDifference (Slice)
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.Memory
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def readType : Traversal → Ctypes.type
  | .search => LibcFunction.prototype
  | .compare => LibcMemcmp.prototype

private theorem exported {slot : Nat} {fn : function} {ty : Ctypes.type}
    (member : (key slot,.Gfun (.Internal fn)) ∈ (Static.image image).prog_defs)
    (proto : type_of_fundef (.Internal fn) = ty) :
    checkedImport image (key slot) ty = some fn := by
  exact (checkedImport_iff unique).mpr
    ⟨List.mem_map_of_mem (f := Prod.fst) member,member,proto⟩

theorem readExport (op : Traversal) :
    checkedImport image (key (readIndex op)) (readType op) = some (readFn op) :=
  exported (registered.atSlot (CProgram.ScalarRegistry.preserved consumer (readerAt op))) (by cases op <;> rfl)

theorem writeExport (op : MemoryWriter) :
    checkedImport image (key (writeIndex op)) (Writer.prototype op) = some (writeFn op) :=
  exported (registered.atSlot (CProgram.ScalarRegistry.preserved consumer (writerAt op))) rfl

theorem clientExport :
    checkedImport image (key 5) Native.RecordClient.prototype = some client :=
  exported (registered.atSlot consumerAt) rfl

/-- The actual bindings and the callable proofs concern the same functions.
The statement applies to any recovered program, including its global environment. -/
structure Exports (p : program) : Prop where
  unique : ((Static.image p).prog_defs.map Prod.fst).Nodup
  initialized : ∃ m, Genv.init_mem (Static.image p) = some m
  readers : ∀ op, checkedImport p (key (readIndex op)) (readType op) = some (readFn op) ∧
    op.Implements (readFn op)
  writers : ∀ op, checkedImport p (key (writeIndex op)) (Writer.prototype op) = some (writeFn op) ∧
    op.Implements (writeFn op)
  consumer : checkedImport p (key 5) Native.RecordClient.prototype = some client

theorem exports : Exports image :=
  ⟨unique,initialized,fun op => ⟨readExport op,op.lowering (readReady op)⟩,
   fun op => ⟨writeExport op,op.lowering op.linearReady⟩,clientExport⟩

variable {p : program}

theorem Exports.links (pub : Exports p) :
    Native.RecordClient.Links (globalenv p) empty_env (readFn .search)
      (writeFn .move) (writeFn .fill) :=
  ⟨(pub.readers .search).2,(pub.writers .move).2,(pub.writers .fill).2,
    checkedImport_resolves pub.unique (pub.readers .search).1 (PTree.gempty ..),
    checkedImport_resolves pub.unique (pub.writers .move).1 (PTree.gempty ..),
    checkedImport_resolves pub.unique (pub.writers .fill).1 (PTree.gempty ..)⟩

abbrev Consumes (p : program) := Native.RecordClient.Consumes (globalenv p)

theorem Exports.consumes (pub : Exports p) : Consumes p client :=
  (Native.RecordClient.lowering admitted.ready).2 pub.links

theorem Exports.checkedClient (pub : Exports p) {f : function}
    (found : checkedImport p (key 5) Native.RecordClient.prototype = some f) : Consumes p f := by
  cases Option.some.inj (found.symm.trans pub.consumer)
  exact pub.consumes

open LeanC.Native.Resource LeanC.LibcScan LeanC.ConsumeRecord
open CompCert4Lean.Common.Events (E0)

/-- The actual return and final memory must be explained by one source
execution. Its history is a source observation. The Clight observation
here is the external trace and the frame on the caller's memory. -/
def Refines (p : program) : Prop :=
  ∀ {h : CHeap scalarTarget} {dn c : Int} {start n : Nat}
    {ref : CDynamicMemoryBlock h ⟨byte,dn⟩} {w : Contents} {xs : Bytes n}
    {ids : Blocks} {m : mem}, ValidContents h w → Slice w ref start xs →
    InRange .s32 c → Realizes h ids m → Agrees h w ids m → ∀ xi : ExternalCalls,
    Returns standard Native.RecordClient.bounds n xi (globalenv p) (.Internal client)
      [ptrValue byte (ids ref.id) start,intValue .s32 c,intValue .u64 n] m
      fun tr value after => tr = E0 ∧ Realizes h ids after ∧
        Mem.unchanged_on (Transfer.outside m (ids ref.id) start n) m after ∧
        ∃ len y log, value = intValue .u64 (len : Nat) ∧ Agrees h y ids after ∧
          LeanC.RecordClient.runs LeanC.RecordClient.providers ref start xs ⟨c,w,len,y,log⟩

theorem Exports.refines {p : program} (pub : Exports p) : Refines p := by
  intro h dn c start n ref w xs ids m ok s arg world agree xi k cont
  apply Total.weaken (pub.consumes ok s arg world agree xi k cont)
  rintro _ _ ⟨⟨v,after,endState,silent,result,live,frame,y,known,post⟩,budget⟩
  exact ⟨⟨v,after,endState,silent,live,frame,_,y,_,result,known,
    LeanC.RecordClient.of_post (sourceVerified.admitted n) publication ok s arg post⟩,budget⟩

end LeanC.MemoryLibrary
