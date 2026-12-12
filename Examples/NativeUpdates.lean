import LeanC.Construction
import Examples.NativeStatic

namespace Examples.NativeUpdates
open LeanC.Clight.ObjectModel
open LeanC LeanC.Clight LeanC.Native LeanC.Native.Resource LeanC.Native.Aggregate
open Examples.NativeComposite Examples.NativeResources Examples.NativeResources.Field
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def basic := (writeReady.covered (fun _ => 80) .nil).deliver

theorem monitoredWrite : selectedField.PreparedUpdate ctx (fun i => raw i.1) rhs :=
  selectedField.prepareUpdate ctx _ (fun i => initialized i.1) rhs (writeReady.resources.transfer rfl)

-- The pure-read history rule alone cannot justify a memory update.
example : True := by
  fail_if_success have _ := monitoredWrite.covered (fun _ => 80) rules
  trivial

instance (cap : EventLimit) : HistoryLaw storeHistory observable cap where
  sound _ _ h := by
    obtain ⟨rfl, _⟩ := h
    exact Nat.zero_le _

def update := monitoredWrite.assign (fun _ => 80) rules (fun _ => Mem.empty.nextblock)
def deliveredWrite := (monitoredWrite.covered (fun _ => 80) rules).deliver

theorem costs (n : Nat) : update.steps.val n = 1 ∧ update.space.peak.val n = 0 ∧
    update.space.retained.val n = 0 ∧ update.code = basic.val := ⟨rfl, rfl, rfl, rfl⟩

def temps (i : Input) := (bindings i).temps slots.length

theorem matched (i : Input) : IntegerMatches ((bindings i).inScope slots) (temps i) :=
  (bindings i).initialized slots

private theorem answer (x : Int) : windowValue false 5 x = x % 32 := by
  change (x - 0).fmod 32 + 0 = _
  rw [Int.sub_zero, Int.fmod_eq_emod_of_nonneg _ (by decide), Int.add_zero]

private theorem tick : Tick (required rules) (withExtras oneStepCosts ctx.store) 80 := by
  intro s t same
  have h := standard_tick 80 s t same
  exact ⟨h.1, h.2.1, Nat.zero_le _, trivial⟩

def program := statement.Ssequence deliveredWrite.val deliveredRead.val

theorem actual : program = .Ssequence update.code (.Sset (tempId slots.length) checked.val.2.2) := rfl


/-- Every U64 and every initial 16-bit carrier. The two sequencing steps,
assignment and actual reload are all included. Setup precedes the budget. -/
theorem write_read (ge : genv) (envEq : ge.genv_cenv = checked.val.1)
    (initial : mem) (i : Input) :
    let vars := [(tempId 0, annotation (root false 6 false table))]
    ∃ e m ready, alloc_variables ge empty_env initial vars e m ∧
      Mem.store .Mint16unsigned m initial.nextblock (zOfInt 10) (represent (raw i.1)) = some ready ∧
      ∀ xi fn c, let start := state.State fn program c e (temps i) ready
        Total xi ge start fun xs last =>
          (∃ v after, Mem.store .Mint16unsigned ready initial.nextblock (zOfInt 10) v = some after ∧
            last = .State fn .Sskip c e (PTree.set (tempId slots.length) (represent (i.2.val % 32)) (temps i)) after) ∧
          Budget start xs last 4 0 0 ∧ (events xs).length = 0 := by
  intro vars
  obtain ⟨e,m,alloc⟩ := allocate_frame ge empty_env initial vars
  have init := initialized i.1
  obtain ⟨off,bf,ready,coord,stored,pre,access⟩ := initialize_writable_field nested_exact fits
    readable_field envEq alloc (List.nodup_cons.mpr ⟨List.not_mem_nil, .nil⟩) (n := 0) rfl init
  cases Option.some.inj (coord.symm.trans offset)
  refine ⟨e, m, ready, alloc, stored, ?_⟩
  intro xi fn c start
  let Q : Post := fun _ le' after =>
    (∃ v, Mem.store .Mint16unsigned ready initial.nextblock (zOfInt 10) v = some after) ∧
    le' = PTree.set (tempId slots.length) (represent (i.2.val % 32)) (temps i)
  let operation := monitoredWrite.assign (fun _ => 80) rules (fun _ => initial.nextblock)
  have first := operation.execute i xi ge fn
    (.Kseq (.Sset (tempId slots.length) checked.val.2.2) c) e (temps i) ready
    ⟨matched i, _, _, pre, access⟩
  let charge := withExtras oneStepCosts ctx.store
  have run : Executes (required rules) (sequenceCost (required rules) charge charge charge)
      80 xi ge fn c e (temps i) ready program Q := by
    apply Executes.seq tick first
    rintro tr le' after ⟨⟨rfl, rfl, pos, bits, coord', write, read⟩,_⟩
    cases Option.some.inj (coord'.symm.trans offset)
    have value := read ge e (temps i) envEq pre.2.2.1
    change ExactValue _ _ _ _ _ (represent (windowValue false 5 i.2.val)) at value
    rw [answer] at value
    apply Executes.set value (tick _ _ rfl)
    obtain ⟨v, replacement⟩ := write.store
    exact ⟨⟨v, replacement⟩, rfl⟩
  apply Total.weaken run
  rintro xs last ⟨⟨le', after, eq, ⟨v, replacement⟩, tempsEq⟩, time, space, quiet, _⟩
  exact ⟨⟨v, after, replacement, by rw [eq, tempsEq]⟩, ⟨time, space.space, space.exit⟩,
    Nat.eq_zero_of_le_zero quiet⟩

end Examples.NativeUpdates
