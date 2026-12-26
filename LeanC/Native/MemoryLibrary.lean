import LeanC.Contract.MemoryModule
import LeanC.Native.LibraryExport
import LeanC.Native.RecordClient

/-! All six definitions come from the same checked source registry.
The consumer is a callable provider and remains the designated entry. -/
namespace LeanC.MemoryLibrary
open LeanC.Native
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

abbrev key := Static.poolId 0
abbrev readFn (op : Traversal) := op.lower (readReady op)
abbrev writeFn (op : MemoryWriter) := op.lower op.linearReady
abbrev client := Native.RecordClient.definition LeanC.RecordClient.ready

def link (source : SourceVerified) : program := source.installed.linked

def image := link sourceVerified

theorem image_eq : image =
    ⟨[(key 0,.Gfun (.Internal (readFn .compare))),
      (key 1,.Gfun (.Internal (readFn .search))),
      (key 2,.Gfun (.Internal (writeFn .fill))),
      (key 3,.Gfun (.Internal (writeFn .copy))),
      (key 4,.Gfun (.Internal (writeFn .move))),
      (key 5,.Gfun (.Internal client))],
     [key 0,key 1,key 2,key 3,key 4,key 5],key 5,[],PTree.empty _,rfl⟩ := rfl

theorem unique : ((Static.image image).prog_defs.map Prod.fst).Nodup :=
  registered.distinct

theorem initialized : ∃ m, Genv.init_mem (Static.image image) = some m :=
  registered.memory

end LeanC.MemoryLibrary
