import LeanC.Construction
import Examples.NativeComposite
import Examples.SourceComplexity

namespace Examples.NativeResources
open LeanC LeanC.Native LeanC.Native.Resource
open Examples.NativeControl.Wide
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Events (E0 Eapp)

/-- Input size is the width of this fixed-width register, in bits. -/
def size (_ : Input) := 64

def basic := certifyScalarIn (resources := sourceResources) (ScopedDraft.empty [CUInt64Type]) .nil size
  Examples.NativeScalar.checked (tempId 1) fresh

theorem mandatory (n : Nat) :
    basic.steps.val n = 1 ∧ basic.space.peak.val n = 0 ∧ basic.space.retained.val n = 0 :=
  ⟨rfl, rfl, rfl⟩

/-- An extension lives entirely in this client. -/
structure EventLimit where
  count : Nat

instance : CResourceType EventLimit where isResourceType := True
instance : CResource EventLimit where
  zero := ⟨0⟩
  seqCombine a b := ⟨a.count + b.count⟩
  branchCombine a b := ⟨max a.count b.count⟩

def observable : Law EventLimit where
  holds v _ _ xs _ := (events xs).length ≤ v.count
  seq _ _ _ := by
    intro _ _ _ _ _ h k
    rw [events_append, Eapp]
    erw [List.length_append]
    exact Nat.add_le_add h k
  branch _ _ _ := by
    intro _ _ _ h
    cases h with
    | inl a => exact Nat.le_trans a (Nat.le_max_left _ _)
    | inr b => exact Nat.le_trans b (Nat.le_max_right _ _)

abbrev quiet := CContext.setResource (ScopedDraft.empty [CUInt64Type]) (EventLimit.mk 0)
abbrev extra : Rules quiet.rs := .cons observable .nil

-- Before supplying a proof for the resource, certification must fail.
example : True := by
  fail_if_success have _ := certifyScalarIn (resources := sourceResources) quiet extra size Examples.NativeScalar.checked (tempId 1) fresh
  trivial

instance (cap : EventLimit) : PureLaw observable cap where
  sound _ _ h := by
    change (events _).length ≤ cap.count
    rw [h.silent]
    exact Nat.zero_le _

def monitored := certifyScalarIn (resources := sourceResources) quiet extra size Examples.NativeScalar.checked (tempId 1) fresh

def conditional := certifyControlIn (resources := sourceResources) quiet extra size (bindings := bindings)
  (answer := result) (tests := fun _ => 1) selectWide (tempId 1) selected fresh

/-- This context needs both the event law and constant source work. -/
abbrev fast := quiet.requiring (.time TimeComplexity_O1)

def fastConditional := certifyControlIn (resources := sourceResources) fast extra size (bindings := bindings)
  (answer := result) (tests := fun _ => 1) selectWide (tempId 1) selected fresh

theorem fast_conditional :
    costInClass (axis := .time) StepCost TimeComplexity_O1 fastConditional.time ∧
    fastConditional.code = conditional.code :=
  ⟨fastConditional.resources.accepted.2,rfl⟩

namespace Staged
open Examples.SourceComplexity

/-- Lower a construction imported unchanged from the source-only build. -/
def generated := increment.assign (tempId 2) (fun _ => 32) .nil

theorem generated_exact :
    generated.code = .Sset (tempId 2) increment.lower ∧
    I32Correct inc increment.lower ∧
    ∀ n, (generated.usage n).Fits 2 0 :=
  ⟨rfl,increment.correct,increment_bounds⟩

/-- No choice of target, correctness relation, postcondition, or empty
input domain lets the linear call pass the constant-time constructor. -/
theorem no_nested_code {I : Type u} {size : I → Nat}
    {origin : CExpr Examples.SourceComplexity.Scope CInt32Type → statement → Prop}
    {pre : Entry I} {post : I → temp_env → CompCert4Lean.Common.Memory.mem → Post} :
    ¬ Nonempty (Certified Examples.SourceComplexity.fast .nil
      (applyOne linear (applyOne linear x)) origin size pre post) := by
  rintro ⟨c⟩
  exact nested_rejected c.resources.accepted

end Staged

/-- The additional proof leaves the actual generated code unchanged. -/
theorem same_code : monitored.code = basic.code := rfl

theorem conditional_bounds (i : Input) le (init : IntegerMatches (bindings i) le) xi ge fn k e m :
    let start := state.State fn conditional.code k e le m
    Total xi ge start fun xs last =>
      Budget start xs last (conditional.steps.val (size i)) 0 0 ∧ (events xs).length = 0 := by
  apply (conditional.guarantees i xi ge fn k e le m init).weaken
  intro xs last h
  exact ⟨h.2.1, Nat.eq_zero_of_le_zero h.2.2.1⟩

namespace Field
open Examples.NativeComposite
open LeanC.Clight LeanC.Clight.ObjectModel LeanC.Native.Aggregate
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

abbrev ctx := CContext.setResource (ScopedDraft.empty slots) (EventLimit.mk 0)
abbrev rules : Rules ctx.rs := .cons observable .nil
abbrev raw (x : Fin 65536) := (x.val : Int)

def read := certifyFieldReadIn (resources := sourceResources) ctx rules (fun _ => 16) raw nested_exact (tempId 1)
  fits readable_field

private theorem value {x z : Int}
    (h : readFieldValue (.sliceRead .u16 5) 0 x = some z) : z = x % 32 := by
  rw [readFieldValue] at h
  split at h <;> try contradiction
  cases Option.some.inj h
  change (x.fdiv 1 - 0).fmod 32 + 0 = x % 32
  rw [Int.fdiv_eq_ediv_of_nonneg _ (by decide), Int.ediv_one, Int.sub_zero,
    Int.fmod_eq_emod_of_nonneg _ (by decide), Int.add_zero]

/-- For every initial memory and every 16-bit input, allocate a real
frame, initialize the carrier and evaluate the original nested field.
The transition and byte budget covers the read after setup. -/
theorem nested_read (ge : genv) (envEq : ge.genv_cenv = checked.val.1)
    (initial : mem) (x : Fin 65536) :
    let vars := [(tempId 0, annotation (root false 6 false table))]
    ∃ e m after, alloc_variables ge empty_env initial vars e m ∧
      Mem.store .Mint16unsigned m initial.nextblock (zOfInt 10) (represent (raw x)) = some after ∧
      ∀ xi fn k le, let start := state.State fn read.code k e le after
        Total xi ge start fun xs last =>
          last = .State fn .Sskip k e (PTree.set (tempId 1) (represent (raw x % 32)) le) after ∧
          Budget start xs last 1 0 0 ∧ (events xs).length = 0 := by
  intro vars
  obtain ⟨e,m,alloc⟩ := allocate_frame ge empty_env initial vars
  have init : rawRange (.sliceRead .u16 5) (raw x) := by
    change 0 ≤ (x.val : Int) ∧ (x.val : Int) < 65536
    omega
  obtain ⟨off,bf,after,coord,stored,pre⟩ := initialize_field nested_exact fits readable_field
    envEq alloc (List.nodup_cons.mpr ⟨List.not_mem_nil, .nil⟩) (n := 0) rfl init
  cases Option.some.inj (coord.symm.trans offset)
  refine ⟨e, m, after, alloc, stored, ?_⟩
  intro xi fn k le start
  apply (read.guarantees x xi ge fn k e le after pre).weaken
  intro xs last h
  obtain ⟨⟨le',m',stop,_,same,y,slice,z,coords,result,_,out,_⟩,budget,quiet⟩ := h
  cases Option.some.inj (coords.symm.trans offset)
  have answer := value (x := raw x) (z := z) result
  refine ⟨?_, budget, Nat.eq_zero_of_le_zero quiet.1⟩
  rw [stop, same, out, answer]
  rfl

end Field

end Examples.NativeResources
