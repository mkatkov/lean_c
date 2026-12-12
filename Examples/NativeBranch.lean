import LeanC.Construction
import Examples.NativeOffset
import LeanC.Native.CertifiedBranch

namespace Examples.NativeBranch
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Resource
open Examples.NativeResources (EventLimit observable)
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Maps CompCert4Lean.Lib.Integers
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

abbrev element := ScalarDecl.integer (.fixed .s64)
abbrev slots := [CInt32Type, CPointerType element.type]
abbrev ctx := CContext.setResource (ScopedDraft.empty slots) (EventLimit.mk 0)
abbrev rules : Rules ctx.rs := .cons observable .nil
def ptr : CVarRef (ScopedDraft slots) (CPointerType element.type) := ⟨1,rfl⟩

/-- The absence of a pointer also means there is no heap input to validate. -/
abbrev Input := Option (Heap.Input element)
def flag : Input → Int | none => 0 | some _ => 1
def value : Input → Int | none => -1 | some a => a.value
def size : Input → Nat | none => 0 | some a => Heap.offset element a.count.toNat
def bindings (i : Input) : IntegerBindings := fun j => if j = 0 then some (.s32,flag i) else none

def test : CheckedInteger (ScopedDraft slots) bindings (.fixed .s32) flag :=
  .temp _ ⟨0,rfl⟩ (fun _ => rfl) (fun i => by cases i <;> simp only [flag] <;> decide)

def live (i : Input) (h : flag i ≠ 0) : Heap.Input element := match i with
  | none => False.elim (h rfl)
  | some a => a

def load := certifyHeapReadIn (resources := sourceResources) (d := element) ctx rules ptr (tempId 2) (by decide)
def missing : CheckedInteger (ScopedDraft slots) (fun _ : Unit => fun _ => none)
    (.fixed .s64) (fun _ => -1) := .literal .s64 (-1)
def fallback := certifyControlIn (resources := sourceResources) ctx rules (fun _ : Unit => 0)
  (bindings := fun _ => fun _ => none) (answer := fun _ => -1) (tests := fun _ => 0)
  (.integer missing.term) (tempId 2) (.checked missing) (by intros _ i k x h; contradiction)

/-- flag ? *ptr : -1. Each arm has its own input domain and certificate. -/
def choose := certifyBranchIn (resources := sourceResources) ctx rules (yc := ctx.store) (nc := ctx.store) size (tempId 2)
  (bindings := bindings) (test := flag) (tests := fun _ => 0) (value := value)
  (.integer test.term) (.checked test) rfl load fallback live (fun _ _ => ())
  (by intro i h; cases i with
      | none => exact (h rfl).elim
      | some => rfl)
  (by intro i h; cases i with
      | none => rfl
      | some => cases h)
  (by intro i h le m tr le' m' result
      cases i with
      | none => exact (h rfl).elim
      | some a =>
        rw [result.2.2.2.1]
        exact ⟨a.range, PTree.gss _ _ _⟩)
  (by intro i h le m tr le' m' result
      cases i with
      | some => cases h
      | none =>
        rw [result.2.2.2]
        exact ⟨by decide, PTree.gss _ _ _⟩)

private theorem matched (i : Input) {le : temp_env}
    (found : PTree.get (tempId 0) le = some (intValue .s32 (flag i))) :
    IntegerMatches (bindings i) le := by
  intro j k x h
  unfold bindings at h
  split at h
  · subst j; cases Option.some.inj h; exact found
  · contradiction

theorem evaluate (i : Input) {le : temp_env} {m : mem}
    (found : PTree.get (tempId 0) le = some (intValue .s32 (flag i)))
    (ready : ∀ a, i = some a → Heap.Matches ptr a le m)
    (xi : ExternalCalls) (ge : genv) (fn : function) (k : cont) (e : env) :
    let start := state.State fn choose.code k e le m
    Total xi ge start fun xs last =>
      last = .State fn .Sskip k e (PTree.set (tempId 2) (intValue .s64 (value i)) le) m ∧
      Budget start xs last 2 0 0 ∧ (events xs).length = 0 := by
  intro start
  apply Total.weaken (choose.guarantees i xi ge fn k e le m ⟨matched i found, ?_⟩)
  · rintro xs last ⟨⟨le',m',eq,_,out⟩,budget,quiet,_⟩
    refine ⟨?_,budget,Nat.eq_zero_of_le_zero quiet⟩
    cases i with
    | none =>
      rw [dite_eq_right (fun h => h rfl)] at out
      rw [eq,out.2.1,out.2.2.2]
      rfl
    | some a =>
      rw [dite_eq_left (show flag (some a) ≠ 0 from by simp [flag])] at out
      rw [eq,out.2.1,out.2.2.2.1]
      rfl
  · split
    · rename_i h
      exact ready _ (by cases i with
        | none => exact (h rfl).elim
        | some => rfl)
    · intro _ _ _ h; contradiction

/-- In particular an absent, null or stale pointer is harmless when the
flag is zero. The statement still contains the dereference. -/
theorem skipped {le : temp_env} (m : mem)
    (off : PTree.get (tempId 0) le = some (intValue .s32 0))
    (xi : ExternalCalls) (ge : genv) (fn : function) (k : cont) (e : env) :
    let start := state.State fn choose.code k e le m
    Total xi ge start fun xs last =>
      last = .State fn .Sskip k e (PTree.set (tempId 2) (intValue .s64 (-1)) le) m ∧
      Budget start xs last 2 0 0 ∧ (events xs).length = 0 :=
  evaluate none off (by intros; contradiction) xi ge fn k e

end Examples.NativeBranch
