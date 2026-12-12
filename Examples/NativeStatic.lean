import LeanC.Native.StaticConstruction
import LeanC.Native.ObjectConstruction
import Examples.SourceObjects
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

abbrev ctx := CContext.setResource (ScopedDraft.empty []) (EventLimit.mk 0)
abbrev rules : Rules ctx.rs := .cons observable .nil

theorem preparedFirst : PreparedIndex ctx first checked ⟨0,by decide⟩ :=
  prepareIndex ctx first checked ⟨0,by decide⟩

def tableRead := preparedFirst.assign rules entries 1

/-- The text and both copies of the table occupy distinct blocks. -/
theorem distinct_tables :
    poolBlock 0 (lits := entries) (pos := 1) (lit := checked) rfl ≠
    poolBlock 0 (lits := entries) (pos := 2) (lit := checked) rfl := by
  obtain ⟨_,_,_,_,_,_,_,all⟩ := realized 0 entries [] (Nat.zero_le _)
  have a := (all (pos := 1) (lit := checked) rfl).2.1
  have b := (all (pos := 2) (lit := checked) rfl).2.1
  exact differentBlocks (by decide) a b

theorem initializer_size :
    ((image (poolProgram 0 entries)).prog_defs.map initializerBytes).sum = 17 :=
  (poolBytes 0 entries).symm.trans sizes.2

def address := (localDouble.prepareConstant.covered .nil).deliver

theorem signed_read :
    let prog := poolProgram 0 entries
    let ge := globalenv prog
    ∃ m, Genv.init_mem (image prog) = some m ∧
      ∃ e entered b after, alloc_variables ge empty_env m [] e entered ∧
        Mem.free_list entered (blocks_of_env ge e) = some after ∧
        Static.Initialized ge (poolId 0 1) checked.source after b ∧
        ∀ xi fn k le, let start := state.State fn tableRead.code k e le entered
          Total xi ge start fun xs last =>
            last = .State fn .Sskip k e (PTree.set (tempId 0) (represent (-32768)) le) entered ∧
            Budget start xs last 1 0 0 ∧ (events xs).length = 0 := by
  intro prog ge
  obtain ⟨m,e,entered,after,init,run,freed,all⟩ := realized 0 entries [] (Nat.zero_le _)
  obtain ⟨visible,_,live,kept⟩ := all (pos := 1) (lit := checked) rfl
  refine ⟨m,init,e,entered,_,after,run,freed,kept,?_⟩
  intro xi fn k le start
  apply (tableRead.guarantees () xi ge fn k e le entered ⟨live,visible⟩).weaken
  intro xs last proof
  obtain ⟨⟨_,_,rfl,_,rfl,rfl,_⟩,budget,event,_⟩ := proof
  exact ⟨rfl,budget,Nat.eq_zero_of_le_zero event⟩

def ptr := ((prepare ctx text utf8).covered rules entries 0).deliver

def byteRead (i : Fin 5) := (prepareIndex ctx (byte i) utf8 i).assign rules entries 0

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
