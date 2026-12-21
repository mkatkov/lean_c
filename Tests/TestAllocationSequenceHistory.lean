import Tests.TestAllocationPreservation

/-! Can the Clight peak of a sequence be recovered from its two histories?
Budget.seq gives the upper bound. For equality we need an overlap witness
at the peak of the second operation. Source live counts are in elements,
whereas these Clight budgets count accessible bytes relative to entry. -/
namespace TestAllocationSequenceHistory
open LeanC LeanC.Clight LeanC.Native LeanC.Native.Resource LeanC.Native.Heap
open LeanC.Contracts.Allocation LeanC.Native.AllocationHistory
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq (intOfZ zOfInt intOfZ_zOfInt)
open CompCert4Lean.Lib.Maps CompCert4Lean.Lib.Integers
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {m mid after : mem} {n p : Nat} {xs ys : History}
    {h : CHeap scalarTarget} {ids : Blocks} {d : ScalarDecl} {obs : Observation}

/-- A fresh region contributes a disjoint set of accessible bytes,
including the eight addresses immediately preceding its payload. -/
private theorem witness {b : block} (new : ¬ Mem.valid_block m b)
    (region : Region after b n) :
    ∃ bytes : List Address, bytes.Nodup ∧ bytes.length = n+8 ∧
      ∀ a ∈ bytes, a.1 = b ∧ live after a ∧ ¬ live m a := by
  let f := fun i : Nat => (b,zOfInt ((i : Int) - 8))
  refine ⟨(List.range (n+8)).map f,?_,by simp,?_⟩
  · apply List.Pairwise.map _ _ List.nodup_range
    intro i j ne eq
    have same := congrArg (fun a => intOfZ a.2) eq
    simp only [f,intOfZ_zOfInt] at same
    omega
  intro a ha
  obtain ⟨i,lt,rfl⟩ := List.mem_map.mp ha
  refine ⟨rfl,(region.permission _ _ _).mpr ?_,fun perm => new (Mem.perm_valid_block _ _ _ _ _ perm)⟩
  have bound := List.mem_range.mp lt
  simp only [f,intOfZ_zOfInt]
  omega

/-- A first operation may have had a higher peak than its retained
region. The second grant witnesses the retained region and a new one
simultaneously, even if the old region will be released during resize. -/
theorem overlap (first : ∀ cap, Fits m xs cap ↔ p ≤ cap)
    (exit : Extra m mid (n+8))
    (world : Realizes h ids mid)
    (kept : ∀ t, Realizes h ids t → Region t m.nextblock n)
    (grant : Grant h ids mid d obs ys)
    (space : Fits mid ys (peak d obs)) (cap : Nat) :
    Fits m (xs ++ ys) cap ↔ max p (n+8 + peak d obs) ≤ cap := by
  constructor
  · intro fits
    apply Nat.max_le.mpr
    refine ⟨(first _).mp (fun x hx => fits x (List.mem_append_left _ hx)),?_⟩
    obtain ⟨installed,pre,tail,frame,acquired,rfl,_,region,liveOld,_⟩ := grant
    have valid := (kept _ world).valid
    obtain ⟨left,u,l,a⟩ := witness (m := m) (Nat.lt_irrefl _) (kept _ liveOld)
    obtain ⟨right,v,r,b⟩ := witness (m := m) (fun lt => Nat.lt_irrefl _ (Nat.lt_trans valid lt)) region
    have both := fits (E0,.Returnstate (.Vptr mid.nextblock Ptrofs.zero) frame acquired)
      (List.mem_append_right _ (List.mem_append_right _
        (List.mem_cons_of_mem _ (List.mem_cons_self ..))))
    have count : (left ++ right).length ≤ cap := by
      apply both
      · refine List.nodup_append.mpr ⟨u,v,?_⟩
        rintro x hx _ hy rfl
        have eq := (a x hx).1.symm.trans (b x hy).1
        rw [eq] at valid
        exact Nat.lt_irrefl _ valid
      intro x hx
      exact (List.mem_append.mp hx).elim (fun hin => (a x hin).2) (fun hin => (b x hin).2)
    rw [List.length_append,l,r] at count
    unfold peak
    rw [installed]
    exact count
  · intro bound x hx bytes unique all
    obtain ⟨lo,hi⟩ := Nat.max_le.mp bound
    rcases List.mem_append.mp hx with early | late
    · exact (first _).mpr lo x early bytes unique all
    exact Nat.le_trans ((exit.trans (space x late)) bytes unique all) hi

open Examples.NativeAdmission (Input request response decision code slots bindings monitored rules)
open Examples.NativeHeap (element)

variable {i : Input} {t : CHeap scalarTarget} {contents : Contents} {le : temp_env}
    {xi : ExternalCalls} {fn : function} {k : cont}

private theorem one (on : decision i ≠ 0) (world : Realizes h ids m)
    (agree : Agrees h contents ids m) (init : IntegerMatches ((bindings i).inScope slots) le)
    (out : CAllocationResult (.fresh (heap := h)) (request i) (response i) t) :
    let size := offset element i.1.val.toNat + 8
    let mapped := install ids h.nextId m.nextblock
    let start := state.State fn code k empty_env le m
    Total xi allocatorGlobals start fun xs last =>
      Grant h ids m element (observe out) xs ∧
      (∀ cap, Fits m xs cap ↔ size ≤ cap) ∧
      Budget start xs last 6 size size ∧ events xs = E0 ∧
      ∃ next after, last = .State fn .Sskip k empty_env next after ∧
        Realizes t mapped after ∧ Agrees t (forget contents h.nextId) mapped after ∧
        IntegerMatches ((bindings i).inScope slots) next := by
  intro size mapped start
  obtain ⟨_,_,exec⟩ := AllocationHistory.fresh (xi := xi) (fn := fn) (k := k)
    (ge := allocatorGlobals) (e := empty_env)
    monitored rules i world @agree out init (fun _ => ⟨rfl,tempId 0,rfl,rfl⟩)
  apply Total.weaken exec
  rintro xs _ ⟨⟨_,⟨next,after,rfl,post⟩,corr⟩,cost⟩
  obtain ⟨ref,got⟩ := (monitored.decision.agrees i out).mp on
  have installed : (observe out).installed = some ref.id := by unfold observe; erw [got]; rfl
  change Corresponds h ids m element (observe out) xs _ at corr
  rcases post with ⟨r,_,quiet,rfl,new,match',_⟩ | ⟨none',_⟩
  · refine ⟨?_,?_,⟨cost.1,cost.2.1.space,cost.2.1.exit⟩,quiet,_,_,rfl,new,match',?_⟩
    · rcases corr.2.2 with ⟨none',_⟩ | grant
      · rw [installed] at none'; contradiction
      exact grant
    · intro cap
      rw [corr.1,peak,reserved,installed]
      rfl
    · intro j kind z found
      erw [PTree.gso _ _ (result_fresh (bindings i) slots j kind z found)]
      exact init _ _ _ found
  · rw [got] at none'; contradiction

private theorem framed {s t : state} (enter : memoryOf s = m) (resume' : memoryOf t = mid)
    (peak' : ∀ cap, Fits m xs cap ↔ p ≤ cap) (exit : Extra m mid p) (cap : Nat) :
    Fits m ((E0,s) :: (xs ++ [(E0,t)])) cap ↔ p ≤ cap := by
  constructor
  · exact fun fits => (peak' _).mp fun x hx => fits x (.tail _ (List.mem_append_left _ hx))
  intro le' x hx
  rcases List.mem_cons.mp hx with rfl | later
  · rw [show memoryOf (E0,s).2 = m from enter]
    exact fun bs u ok => Nat.le_trans (Extra.same _ bs u ok) (Nat.zero_le _)
  rcases List.mem_append.mp later with inside | last
  · exact (peak' _).mpr le' x inside
  obtain rfl := List.mem_singleton.mp last
  rw [show memoryOf (E0,t).2 = mid from resume']
  exact fun bs u ok => Nat.le_trans (exit bs u ok) le'

/-- Two distinct fresh generations with the same positive input. The
statement overwrites its result temporary on the second call. Both
regions remain live at the second malloc return. -/
theorem twice (on : decision i ≠ 0) (m : mem) (xi : ExternalCalls) (fn : function) (k : cont) :
    let h := CHeap.empty scalarTarget
    let size := offset element i.1.val.toNat + 8
    let start := state.State fn (.Ssequence code code) k empty_env (Examples.NativeAdmission.inputs i) m
    ∃ h₁ h₂, ∃ a : CAllocationResult (.fresh (heap := h)) (request i) (response i) h₁,
      ∃ b : CAllocationResult (.fresh (heap := h₁)) (request i) (response i) h₂,
      h₂.liveCells = h.liveCells + i.1.val.toNat + i.1.val.toNat ∧
      Total xi allocatorGlobals start fun xs last =>
        Actual xi allocatorGlobals start xs last ∧ events xs = E0 ∧
        Budget start xs last 14 (size + size) (size + size) ∧
        (∀ cap, Fits m xs cap ↔ size + size ≤ cap) ∧
        ∃ pre post s t,
          xs = (E0,s) :: (pre ++ (E0,t) :: post) ∧
          Grant h (fun _ => m.nextblock) m element (observe a) pre ∧
          Grant h₁ (fun _ => m.nextblock) (memoryOf t) element (observe b) post ∧
          (∀ cap, Fits m pre cap ↔ size ≤ cap) ∧
          (∀ cap, Fits (memoryOf t) post cap ↔ size ≤ cap) ∧
          ∃ final, last = .State fn .Sskip k empty_env final (memoryOf last) ∧
            Realizes h₂ (install (fun _ => m.nextblock) h₁.nextId (memoryOf t).nextblock)
              (memoryOf last) := by
  intro h size start
  let ids : Blocks := fun _ => m.nextblock
  obtain ⟨h₁,a⟩ := h.allocate .fresh (request i) (response i)
  obtain ⟨h₂,b⟩ := h₁.allocate .fresh (request i) (response i)
  refine ⟨h₁,h₂,a,b,?_,?_⟩
  · rw [monitored.live i b,monitored.live i a,cells,ite_eq_right on]
  apply Total.record
  let le := Examples.NativeAdmission.inputs i
  let s := state.State fn code (.Kseq code k) empty_env le m
  refine Total.step ⟨E0,s,(Main.begin_sequence ..).mpr ⟨rfl,rfl⟩⟩ ?_
  intro tr tmp step
  obtain ⟨rfl,rfl⟩ := (Main.begin_sequence ..).mp step
  have left := one (fn := fn) (k := .Kseq code k) (xi := xi) on
    (Realizes.empty ids m) (@Agrees.empty _ ids m)
    (IntegerBindings.restrict (Examples.NativeAdmission.inputs_match i) slots) a
  apply Total.thenDo left
  rintro pre _ ⟨grant₁,first,budget,quiet,le',mid,rfl,world,agree,init⟩
  let t := state.State fn code k empty_env le' mid
  refine Total.step ⟨E0,t,(Main.resume_sequence ..).mpr ⟨rfl,rfl⟩⟩ ?_
  intro tr tmp step
  obtain ⟨rfl,rfl⟩ := (Main.resume_sequence ..).mp step
  apply Total.weaken (one (fn := fn) (k := k) (xi := xi) on world @agree init b)
  rintro post last ⟨grant₂,second,budget₂,quiet',final,after,done,realized,_⟩
  have eq : install ids h.nextId m.nextblock = ids := by
    funext j
    unfold install
    by_cases eq : j = h.nextId
    · exact ite_eq_left eq
    exact ite_eq_right eq
  rw [eq] at grant₂ realized
  have endMem : memoryOf last = after := by rw [done]; rfl
  refine ⟨?_,?_,?_,pre,post,s,t,rfl,grant₁,grant₂,first,second,final,?_,?_⟩
  · simp only [events,events_append,quiet,quiet']; rfl
  · have beginBudget : Budget start [(E0,s)] s 1 0 0 :=
      ⟨Nat.le_refl _,by intro x hx; cases List.mem_singleton.mp hx; exact Extra.same _,Extra.same _⟩
    have resumeBudget : Budget (.State fn .Sskip (.Kseq code k) empty_env le' mid)
        [(E0,t)] t 1 0 0 :=
      ⟨Nat.le_refl _,by intro x hx; cases List.mem_singleton.mp hx; exact Extra.same _,Extra.same _⟩
    have total := (beginBudget.seq budget).seq (resumeBudget.seq budget₂)
    simp only [Nat.zero_add,Nat.zero_max,Nat.max_eq_right (Nat.le_add_right _ _),
      List.cons_append,List.nil_append] at total
    exact total
  case refine_4 => rw [endMem]; exact done
  case refine_5 => rw [endMem]; exact realized
  intro cap
  rw [eq] at world
  have kept : ∀ u, Realizes h₁ ids u → Region u m.nextblock (offset element i.1.val.toNat) := by
    intro u realized
    obtain ⟨ref,got⟩ := (monitored.decision.agrees i a).mp on
    exact realized.live _ _ ref.live
  have amount : peak element (observe b) = size := by
    obtain ⟨ref,got⟩ := (monitored.decision.agrees i b).mp on
    unfold peak reserved observe
    erw [got]
    rfl
  have upper : Fits mid post (peak element (observe b)) := by
    rw [amount]
    exact (second size).mpr (Nat.le_refl _)
  have bounds := overlap (framed (s := s) (t := t) rfl rfl first budget.exit)
    budget.exit world kept grant₂ upper cap
  rw [amount,Nat.max_eq_right (Nat.le_add_right _ _)] at bounds
  simp only [List.cons_append,List.append_assoc,List.nil_append] at bounds
  exact bounds

/-- One source cell per grant, ten additional accessible bytes per
component. Taking the maximum of those two local peaks fails. -/
theorem counterexample (m : mem) (xi : ExternalCalls) (fn : function) (k : cont) :
    let i := TestAllocationPreservation.input true
    let start := state.State fn (.Ssequence code code) k empty_env (Examples.NativeAdmission.inputs i) m
    ∃ xs last pre post s t, Actual xi allocatorGlobals start xs last ∧
      xs = (E0,s) :: (pre ++ (E0,t) :: post) ∧
      Fits m pre 10 ∧ Fits (memoryOf t) post 10 ∧
      ¬ Fits m xs (max 10 10) ∧ (∀ cap, Fits m xs cap ↔ 20 ≤ cap) := by
  intro i start
  obtain ⟨_,_,_,_,_,exec⟩ := twice (i := i) (by decide) m xi fn k
  obtain ⟨xs,last,_,path,_,_,peak',pre,post,s,t,eq,_,_,left,right,_⟩ := exec.execution
  refine ⟨xs,last,pre,post,s,t,path,eq,(left 10).mpr (by decide),(right 10).mpr (by decide),?_,peak'⟩
  exact fun small => (by decide : ¬ 20 ≤ 10) ((peak' 10).mp small)

end TestAllocationSequenceHistory
