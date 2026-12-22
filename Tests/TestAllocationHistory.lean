import Examples.NativeHeapMain
import Examples.SourceAllocation
import Examples.SourceCall

/-! A silent, temporary allocation. Separate the source price of an
operation from the evidence that a grant occurred in a real execution. -/
namespace TestAllocationHistory
open LeanC LeanC.Native LeanC.Native.Resource
open Examples.CopyIndex (counts countLaw)

section Source
open Examples.NativeAdmission
open Examples.NativeHeap (element)
open Examples.IntegerSum (invocation budget admitted)
open Examples.NativeVolatile (sampleRef sampleContract)

/-- Count reservations. The nested sampler is an external assumption
at source level. Its per-invocation allowance is an explicit parameter. -/
def reservations (price : ExactCount) : SourceCharges ExactCount :=
  {counts (fun _ site => if site.slot = sampleRef.toNat then price else ⟨0⟩) with
    dispatch := ⟨0⟩
    store := fun _ => ⟨0⟩
    returning := fun _ => ⟨0⟩
    copyPrefix := fun _ _ _ => ⟨0⟩
    reserve := fun _ _ => ⟨1⟩}

/-- Price the guard and both alternatives. A refusal on a particular
input can use less. Freeing the allocation preserves the reservation count. -/
def temporary : SourceCosts := SourceCosts.seq
  (Heap.Usage.freshCharges check count.term element id)
  (Heap.Usage.releaseCharges base)

theorem charge (price : ExactCount) : temporary (reservations price) = ⟨1⟩ := rfl

theorem denied :
    ¬ Heap.PreparedFresh ((Heap.freshLimits slots).limiting (reservations ⟨0⟩) countLaw ⟨0⟩)
      check decision element count response requested id := by
  intro h
  exact (by decide : ¬ 1 ≤ 0) h.additional.2

abbrev caller := Examples.IntegerSum.limited (budget 31 2) 6
abbrev limited (price : ExactCount) (cap : Nat) :=
  caller.limiting (reservations price) countLaw ⟨cap⟩

/-- Two converted call operands retain all existing work, space and event
obligations. Pricing an inner call at one rules out a zero allowance. -/
theorem nested_iff (price : ExactCount) (cap : Nat) :
    CExpr.ResourceProof (limited price cap) invocation ↔ price.val + price.val ≤ cap := by
  unfold limited
  rw [CExpr.ResourceProof.limiting_iff]
  simp only [admitted, true_and]
  rfl

def site : CallSite :=
  ⟨sampleRef.toNat,sampleContract.signature,sampleContract.declaredTime,sampleContract.declaredMem⟩

/-- Ask whether any price both covers a proposed body and fits the caller.
These are the existing resource obligations only. Establishing that the
body implements the slot requires independent evidence. -/
def Fits (cost : SourceCosts) : Prop :=
  ∃ price, CExpr.ResourceProof (limited price 0) invocation ∧
    (limited price 0).coversCall Examples.NativeVolatile.slots site cost

theorem fits_iff (cost : SourceCosts) :
    Fits cost ↔ caller.coversCall Examples.NativeVolatile.slots site cost ∧
      (cost (reservations ⟨0⟩)).val = 0 := by
  constructor
  · rintro ⟨⟨p⟩,ok,earlier,bound⟩
    have zero : p + p ≤ 0 := (nested_iff _ _).mp ok
    obtain rfl : p = 0 := by omega
    exact ⟨earlier,Nat.eq_zero_of_le_zero bound⟩
  · rintro ⟨earlier,zero⟩
    exact ⟨⟨0⟩,(nested_iff ⟨0⟩ 0).mpr (by decide),earlier,Nat.le_of_eq zero⟩

theorem nested_cases : Fits (count.term.expr.operationCharges none) ∧ ¬ Fits temporary := by
  rw [fits_iff, fits_iff]
  exact ⟨⟨⟨trivial,Nat.zero_le _⟩,rfl⟩,fun h => (by decide : 1 ≠ 0) h.2⟩

/-- For an internal definition at this site, the ordinary accounting rule
would enforce the test. There is currently no CFunc constructor for the
temporary heap sequence. The equality with its source cost is a premise. -/
theorem internal_iff {f : CFunc} {cost : SourceCosts}
    (atSite : (⟨sampleRef.toNat,f.signature,f.declaredTime,f.declaredMem⟩ : CallSite) = site)
    (defined : f.sourceCharges = some (α := Nat → SourceCosts) (fun _ => cost)) :
    (∃ price, CExpr.ResourceProof (limited price 0) invocation ∧
      f.Accounted (limited price 0) sampleRef.toNat) ↔ Fits cost := by
  unfold CFunc.Accounted CFunc.AccountedAt
  rw [defined]
  simp only [atSite,forall_const]
  rfl

/-- The zero-price assumption is accepted for an external leaf. There is
no source body here connecting the price to the heap operations. -/
theorem leaf_gap :
    let c := limited ⟨0⟩ 0
    sampleContract.Accounted c sampleRef.toNat ∧ CExpr.ResourceProof c invocation ∧
      ¬ c.coversCall Examples.NativeVolatile.slots site temporary := by
  exact ⟨(fun _ => trivial),(nested_iff ⟨0⟩ 0).mpr (by decide),fun h =>
    nested_cases.2 ⟨⟨0⟩,(nested_iff ⟨0⟩ 0).mpr (by decide),h⟩⟩

end Source

section Target
open Examples.NativeHeap
open LeanC.Clight LeanC.Clight.IntegerModel
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.AST (cc_default)
open CompCert4Lean.Common.Events (E0 extcall_malloc_ok)
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Lib.Maps CompCert4Lean.Lib.Integers
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- A successful malloc transition observable in the history of states. -/
def Grant (xs : History) : Prop :=
  ∃ pre post k m next bytes, xs = pre ++
    (E0, state.Callstate (.External .EF_malloc [intType .u64] Heap.voidPtr cc_default)
      [Vptrofs (Heap.sizeWord bytes)] k m) ::
    (E0, state.Returnstate (.Vptr m.nextblock Ptrofs.zero) k next) :: post ∧
    Heap.Region next m.nextblock bytes

def direct := statement.Sset (tempId slots.length) (.Ecast countCode.val (intType .u16))

/-- Both statements meet the same result, silence and storage guarantee. -/
def common (n : Input) (code : statement) (s : state) (xs : History) (last : state) : Prop :=
  (∃ le after, last = .State (mainFn n code) .Sskip (.Kseq finish .Kstop) empty_env le after ∧
    PTree.get (tempId slots.length) le = some (result n)) ∧
  events xs = E0 ∧ Budget s xs last 14 (size n + 8) 0

def start (n : Input) (m : mem) (code : statement) :=
  state.State (mainFn n code) code (.Kseq finish .Kstop) empty_env (startTemps n) m

theorem reachable (n : Input) (code : statement) :
    ∃ m, initial_state (harness n code) (initial n m code) ∧
      Silent noProviders (envOf n code) 5 (initial n m code) (start n m code) := by
  obtain ⟨m,init⟩ := initialized n code
  exact ⟨m,init,before_body n m noProviders code⟩

theorem direct_run (n : Input) (m : mem) :
    Total noProviders (envOf n direct) (start n m direct) fun xs last =>
      common n direct (start n m direct) xs last ∧ ¬ Grant xs := by
  have read : ExactValue (envOf n direct) empty_env (startTemps n) m countCode.val
      (intValue .s64 n.val) := temp_exact _ (PTree.gss _ _ _)
  have value := cast_exact (intType .u16) read (int_cast .s64 .u16 (count.evaluates n).range m)
  have edge := value.step_set noProviders (mainFn n direct) (tempId slots.length) (.Kseq finish .Kstop)
  refine .step ⟨_,_, (edge _ _).mpr ⟨rfl,rfl⟩⟩ ?_
  intro tr next h
  obtain ⟨rfl,rfl⟩ := (edge _ _).mp h
  refine .done ⟨⟨⟨_,_,rfl,PTree.gss _ _ _⟩,rfl,(by decide : 1 ≤ 14),?_,Extra.same m⟩,?_⟩
  · intro x hx
    obtain rfl := List.mem_singleton.mp hx
    exact fun _ a b => Nat.le_trans (Extra.same m _ a b) (Nat.zero_le _)
  · rintro ⟨pre,post,k,before,after,bytes,eq,_⟩
    have len := congrArg List.length eq
    simp only [List.length_cons, List.length_nil, List.length_append] at len
    omega

theorem temporary_run (n : Input) (m : mem) :
    Total noProviders (envOf n) (start n m body) fun xs last =>
      common n body (start n m body) xs last ∧ Grant xs ∧ Heap.Dead (memoryOf last) m.nextblock := by
  apply (run (linked n).1 (linked n).2 n m noProviders (mainFn n) (.Kseq finish .Kstop)).record.weaken
  rintro xs _ ⟨path,⟨after,rfl,dead⟩,budget,quiet⟩
  refine ⟨⟨⟨_,_,rfl,PTree.gss _ _ _⟩,List.eq_nil_of_length_eq_zero quiet,budget⟩,?_,dead⟩
  obtain ⟨p⟩ := prepared n
  have read : ExactValue (envOf n) empty_env (startTemps n) m countCode.val
      (intValue .s64 n.val) := temp_exact _ (PTree.gss _ _ _)
  have args := Heap.allocation_args p countCode.property.2.2.type_correct (count.evaluates n).range read
  have fits : size n ≤ 18446744073709551615 :=
    Nat.le_trans (Nat.le_of_eq (Heap.payload_eq p)) p.fits
  obtain ⟨acquired,alloc,region,_⟩ := Heap.malloc (Genv.to_senv (envOf n).genv_genv) m (size n) fits
  match xs with
  | [] => cases (show _ = _ from path)
  | (tr,mid) :: tail =>
    obtain ⟨rfl,rfl⟩ := (Main.begin_sequence _ _ _ _ _ _ _ _ _ _ _).mp path.1
    have next := path.2
    match tail with
    | [] => cases (show _ = _ from next)
    | (tr,mid) :: tail =>
      obtain ⟨rfl,rfl⟩ := (call_entry (linked n).1 args _ _ _ _ _ _).mp next.1
      have rest := next.2
      match tail with
      | [] => cases (show _ = _ from rest)
      | (tr,mid) :: tail =>
        obtain ⟨rfl,rfl⟩ := (call_external (xi := noProviders) (ge := envOf n) (ef := .EF_malloc)
          (Heap.silent_call extcall_malloc_ok alloc) _ _ _ _ _).mp rest.1
        exact ⟨[_],tail,_,_,_,_,rfl,region⟩

end Target
end TestAllocationHistory
