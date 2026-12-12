import LeanC.Construction
import Examples.NativeResources

namespace Examples.NativeStatic
open LeanC LeanC.Clight LeanC.Native LeanC.Native.Resource LeanC.Native.Static
open Examples.NativeResources
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

abbrev Scope := ScopedDraft []
abbrev ctx := CContext.setResource (ScopedDraft.empty []) (EventLimit.mk 0)
abbrev rules : Rules ctx.rs := .cons observable .nil

/-- The original syntax carries the source vector and its range proof. -/
def table : CExpr Scope (CGlobalStaticMemoryBlock CInt16Type 3) :=
  .lit (.tableLit .I16 true 3 ⟨#[-32768, 0, 32767], rfl⟩ rfl) rfl

def first : CExpr Scope CInt16Type := .index table rfl ⟨0, by decide⟩

def checked := (fromExpr table).val

def tableRead := certifyStaticIndexIn (resources := sourceResources) ctx rules first checked ⟨0, by decide⟩ (tempId 0) (tempId 1)

theorem signed_read :
    let prog := Static.singleton (tempId 0) checked.source
    let ge := globalenv prog
    ∃ m, Genv.init_mem (image prog) = some m ∧
      ∃ e entered b after, alloc_variables ge empty_env m [] e entered ∧
        Mem.free_list entered (blocks_of_env ge e) = some after ∧
        Static.Initialized ge (tempId 0) checked.source after b ∧
        ∀ xi fn k le, let start := state.State fn tableRead.code k e le entered
          Total xi ge start fun xs last =>
            last = .State fn .Sskip k e (PTree.set (tempId 1) (represent (-32768)) le) entered ∧
            Budget start xs last 1 0 0 ∧ (events xs).length = 0 := by
  intro prog ge
  obtain ⟨installed, m, _, init, _⟩ := singleton_ready (tempId 0) checked.source
  obtain ⟨e,entered,b,after,run,freed,kept,total⟩ :=
    static_index_in_frame (resources := sourceResources) ctx rules first checked ⟨0, by decide⟩ (tempId 0) (tempId 1)
      ⟨rfl,rfl,rfl,rfl⟩ installed init [] .nil List.not_mem_nil
  refine ⟨m, init, e, entered, b, after, run, freed, kept, ?_⟩
  intro xi fn k le start
  apply (total xi fn k le).weaken
  exact fun _ _ h => ⟨h.1, h.2.2.1, Nat.eq_zero_of_le_zero h.2.2.2.1⟩

/-- Two UTF-8 bytes, an embedded zero, an ASCII byte and the terminator. -/
def text : CExpr Scope (CGlobalStaticMemoryBlock (CCharType Unit) 5) :=
  .lit (.strLit "é\x00X" rfl) rfl

def utf8 := (fromExpr text).val

def ptr := certifyStaticIn (resources := sourceResources) ctx rules text utf8 (tempId 2) (tempId 3)

def byte (i : Fin 5) : CExpr Scope (CCharType Unit) := .index text rfl i

def byteRead (i : Fin 5) := certifyStaticIndexIn (resources := sourceResources) ctx rules (byte i) utf8 i (tempId 2) (tempId 3)

theorem storage :
    globalBytes checked.source = 6 ∧ globalBytes utf8.source = 5 ∧
    utf8.source.values = [195, 169, 0, 88, 0] := by decide +kernel

theorem byte_bounds (i : Fin 5) (size : Nat) :
    (byteRead i).steps.val size = 1 ∧ (byteRead i).space.peak.val size = 0 ∧
      (byteRead i).space.retained.val size = 0 := ⟨rfl,rfl,rfl⟩

example : True := by
  fail_if_success have _ := certifyStaticIndexIn (resources := sourceResources) ctx rules first checked ⟨1, by decide⟩ (tempId 0) (tempId 1)
  trivial

end Examples.NativeStatic
