import LeanC.Native.FrameBudget
import LeanC.Native.CallResources

/-!
Is the sum of frame declarations an attainable space bound? Enumerate
fresh addresses in the actual allocation and follow them through binding.
This applies to function_entry1, where both parameters and locals have
addressable storage. Temporaries are outside this permission model.
-/
namespace LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Common.Memtype
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {g : genv} {e e₀ : env} {m mid last : mem} {b : block} {hi : Z}
    {vars : List (ident × Ctypes.type)} {vs : List val}

private theorem allocated_bytes (alloc : Mem.alloc m .Z0 hi = (mid,b)) :
    ∃ bytes : List Address, bytes.Nodup ∧ bytes.length = (intOfZ hi).toNat ∧
      ∀ a ∈ bytes, live mid a ∧ ¬ live m a := by
  let addr := fun i : Nat => (b, zOfInt (i : Int))
  refine ⟨(List.range (intOfZ hi).toNat).map addr,?_,by simp,?_⟩
  · apply List.Pairwise.map _ _ List.nodup_range
    intro i j ne eq
    have same := congrArg (fun x => intOfZ x.2) eq
    simp only [addr,intOfZ_zOfInt] at same
    omega
  intro a ha
  obtain ⟨i,lt,rfl⟩ := List.mem_map.mp ha
  refine ⟨Mem.perm_implies _ _ _ _ _ _
    (Mem.perm_alloc_2 _ _ _ _ _ alloc _ _ ?_) (.perm_F_any _),
    fun p => Mem.fresh_block_alloc _ _ _ _ _ alloc (Mem.perm_valid_block _ _ _ _ _ p)⟩
  change 0 ≤ intOfZ (zOfInt i) ∧ intOfZ (zOfInt i) < intOfZ hi
  rw [intOfZ_zOfInt]
  have := List.mem_range.mp lt
  omega

/-- Successive allocations preserve earlier bytes. Those earlier bytes
are absent from the new permissions introduced by the tail. -/
private theorem frame_witness (run : alloc_variables g e₀ m vars e mid) :
    ∃ bytes : List Address, bytes.Nodup ∧ bytes.length = frameBytes g vars ∧
      ∀ a ∈ bytes, live mid a ∧ ¬ live m a := by
  induction run with
  | nil => exact ⟨[],by simp,rfl,by simp⟩
  | cons _ _ _ _ _ _ _ _ _ alloc tail ih =>
    obtain ⟨xs,dx,lx,hx⟩ := allocated_bytes alloc
    obtain ⟨ys,dy,ly,hy⟩ := ih
    refine ⟨xs ++ ys,List.nodup_append.mpr ⟨dx,dy,?_⟩,?_,?_⟩
    · rintro x h _ k rfl
      exact (hy x k).2 (hx x h).1
    · rw [List.length_append,lx,ly]
      simp [frameBytes]
    · intro a ha
      rcases List.mem_append.mp ha with l | r
      · obtain ⟨perm,absent⟩ := hx a l
        have keep := frame_keeps_block tail (Mem.perm_valid_block _ _ _ _ _ perm)
        exact ⟨(keep.2 _ _ _).mpr perm,absent⟩
      · exact ⟨(hy a r).1,fun p => (hy a r).2 (Mem.perm_alloc_1 _ _ _ _ _ alloc _ _ _ _ p)⟩

theorem Extra.frame_iff (run : alloc_variables g e₀ m vars e mid) (cap : Nat) :
    Extra m mid cap ↔ frameBytes g vars ≤ cap := by
  constructor
  · intro ok
    obtain ⟨xs,distinct,size,new⟩ := frame_witness run
    rw [← size]
    exact ok xs distinct new
  · exact fun h xs distinct new => Nat.le_trans (Extra.frame run xs distinct new) h

private theorem binding_live (run : bind_parameters g e mid vars vs last) (a : Address) :
    live last a ↔ live mid a := by
  induction run with
  | nil => rfl
  | cons _ _ _ _ _ _ _ _ _ _ assign _ ih =>
    rw [ih]
    cases assign with
    | assign_loc_value _ chunk _ _ store =>
      exact ⟨Mem.perm_store_2 chunk _ _ _ _ _ store _ _ _ _,
        Mem.perm_store_1 chunk _ _ _ _ _ store _ _ _ _⟩
    | assign_loc_copy _ _ _ _ _ _ _ _ _ store =>
      exact ⟨Mem.perm_storebytes_2 _ _ _ _ _ store _ _ _ _,
        Mem.perm_storebytes_1 _ _ _ _ _ store _ _ _ _⟩

variable {fn : function} {xi : ExternalCalls} {k : cont}

/-- Every possible entry step has precisely this many newly accessible
bytes. The result includes by-copy as well as by-value bindings. -/
theorem Extra.entry_iff {tr t} (step : step1 xi g (.Callstate (.Internal fn) vs k m) tr t)
    (cap : Nat) : Extra m (memoryOf t) cap ↔ frameBytes g (fn.fn_params ++ fn.fn_vars) ≤ cap := by
  cases step with
  | step_internal_function _ _ _ _ _ _ _ entry =>
    cases entry with
    | intro _ _ alloc bind _ =>
      rw [← Extra.frame_iff alloc]
      exact ⟨fun h xs d p => h xs d fun a ha =>
        ⟨(binding_live bind a).mpr (p a ha).1,(p a ha).2⟩,
        fun h xs d p => h xs d fun a ha =>
        ⟨(binding_live bind a).mp (p a ha).1,(p a ha).2⟩⟩

/-- Any total return specification must pay for the first transition,
even when the callee never reads a byte of its input. -/
theorem Returns.frame_le {time : StepCost} {peak kept : CellCost} {n : Nat} {post : ReturnPost}
    (h : Returns standard (costs time peak kept) n xi g (.Internal fn) vs m post) :
    frameBytes g (fn.fn_params ++ fn.fn_vars) ≤ peak.val n := by
  have run := h .Kstop rfl
  cases run with
  | done endState =>
    obtain ⟨⟨_,_,eq,_⟩,_⟩ := endState
    cases eq
  | step progress all =>
    obtain ⟨tr,t,enter⟩ := progress
    obtain ⟨_,_,_,_,paid⟩ := (all tr t enter).execution
    exact (Extra.entry_iff enter _).mp ((standard_iff.mp paid).space _ (.head _))

end LeanC.Native.Resource
