import Tests.TestAllocationSequenceHistory
import LeanC.Native.CertifiedComplexity

/-! Exact peak above the entry memory for a finite history of grants,
resizes and releases. A released block may have been live already at entry.
Reuse the existing prepared statements and Clight execution rules. -/
namespace TestAllocationLifetimeHistory
open LeanC LeanC.Clight LeanC.Native LeanC.Native.Resource LeanC.Native.Heap
open LeanC.Native.AllocationHistory
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq (intOfZ zOfInt intOfZ_zOfInt zOfInt_intOfZ)
open CompCert4Lean.Lib.Maps CompCert4Lean.Lib.Integers
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- Enumerate only the newly allocated region. Offset zero starts the payload. -/
def addresses (b : block) (n : Nat) : List Address :=
  (List.range (n+8)).map (fun i : Nat => (b,zOfInt ((i : Int) - 8)))

variable {base m after : mem} {b : block} {n p : Nat} {xs ys : History}
    {bs : List Address} {s t : state} {xi : ExternalCalls} {g : genv}

private theorem distinct : (addresses b n).Nodup := by
  apply List.Pairwise.map _ _ List.nodup_range
  intro i j ne eq
  have same := congrArg (fun a => intOfZ a.2) eq
  simp only [intOfZ_zOfInt] at same
  omega

private theorem member (region : Region after b n) (a : Address) :
    a ∈ addresses b n ↔ a.1 = b ∧ live after a := by
  obtain ⟨loc,off⟩ := a
  constructor
  · intro h
    obtain ⟨i,hi,eq⟩ := List.mem_map.mp h
    cases eq
    refine ⟨rfl,(region.permission _ _ _).mpr ?_⟩
    have bound := List.mem_range.mp hi
    simp only [intOfZ_zOfInt]
    omega
  · rintro ⟨eq,perm⟩
    change loc = b at eq
    subst loc
    have range := (region.permission off _ _).mp perm
    refine List.mem_map.mpr ⟨(intOfZ off + 8).toNat, List.mem_range.mpr (by omega), ?_⟩
    rw [show (((intOfZ off + 8).toNat : Nat) : Int) - 8 = intOfZ off by omega, zOfInt_intOfZ]

/-- Retain the identities as well as the peak. The list contains exactly
the addresses live now that were inaccessible when the history began. -/
structure Account (base : mem) (xs : History) (m : mem) (bs : List Address) (p : Nat) : Prop where
  valid : ∀ b, Mem.valid_block base b → Mem.valid_block m b
  unique : bs.Nodup
  live_iff : ∀ a, a ∈ bs ↔ live m a ∧ ¬ live base a
  covered : bs.length ≤ p
  peak : ∀ cap, Fits base xs cap ↔ p ≤ cap

theorem empty (m : mem) : Account m [] m [] 0 :=
  ⟨fun _ h => h,.nil,by simp,Nat.le_refl _,fun _ => ⟨fun _ => Nat.zero_le _,by simp [AllocationHistory.Fits]⟩⟩

theorem Account.exit (a : Account base xs m bs p) (cap : Nat) :
    Extra base m cap ↔ bs.length ≤ cap := by
  constructor
  · exact fun ok => ok bs a.unique (fun x h => (a.live_iff x).mp h)
  intro enough ys unique good
  exact Nat.le_trans (unique.length_le_of_subset
    (fun x hx => (a.live_iff x).mpr (good x hx))) enough

private theorem Account.bounded (a : Account base xs m bs p)
    (localBound : Fits m ys n) (cap : Nat) (bound : max p (bs.length + n) ≤ cap) :
    Fits base (xs ++ ys) cap := by
  obtain ⟨lo,hi⟩ := Nat.max_le.mp bound
  intro x mem
  rcases List.mem_append.mp mem with early | late
  · exact (a.peak _).mpr lo x early
  have seen := (a.exit _).mpr (Nat.le_refl _)
  exact fun zs u ok => Nat.le_trans ((seen.trans (localBound _ late)) zs u ok) hi

private theorem away (x : Address) (h : live m x) : x.1 ≠ m.nextblock := by
  intro eq
  have lt := Mem.perm_valid_block _ _ _ _ _ h
  rw [eq] at lt
  exact Nat.lt_irrefl _ lt

/-- The cap is exhausted by the grant. Even blocks outside the source
heap cannot have gained an accessible byte elsewhere. -/
private theorem saturated (region : Region after m.nextblock n)
    (bound : Extra m after (n+8)) (x : Address) (here : live after x)
    (ne : x.1 ≠ m.nextblock) : live m x := by
  apply Classical.byContradiction
  intro absent
  have uniq : (x :: addresses m.nextblock n).Nodup :=
    List.nodup_cons.mpr ⟨fun h => ne ((member region x).mp h).1,distinct⟩
  have tooMany := bound _ uniq (by
    intro y hy
    rcases List.mem_cons.mp hy with rfl | inside
    · exact ⟨here,absent⟩
    obtain ⟨eq,perm⟩ := (member region y).mp inside
    exact ⟨perm,fun prev => away y prev eq⟩)
  simp [addresses] at tooMany

/-- The reservation and exit can occur at different points in the history.
The former determines peak, the latter which old addresses to retain. -/
private theorem Account.grantKeeping (a : Account base xs m bs p) (keep : Address → Bool)
    (valid : ∀ b, Mem.valid_block m b → Mem.valid_block after b)
    (region : Region after m.nextblock n)
    (same : ∀ x, live m x → (live after x ↔ keep x = true))
    (other : ∀ x, live after x → x.1 ≠ m.nextblock → live m x)
    (overlap : ∃ u ∈ ys, Region (memoryOf u.2) m.nextblock n ∧
      ∀ x ∈ bs, live (memoryOf u.2) x)
    (bound : Fits m ys (n+8)) :
    Account base (xs ++ ys) after (bs.filter keep ++ addresses m.nextblock n)
      (max p (bs.length + (n+8))) := by
  have uniq : (bs ++ addresses m.nextblock n).Nodup := by
    refine List.nodup_append.mpr ⟨a.unique,distinct,?_⟩
    rintro x hx _ hy rfl
    exact away x ((a.live_iff x).mp hx).1 ((member region x).mp hy).1
  have fresh : ∀ x : Address, x.1 = m.nextblock → ¬ live base x := by
    intro x eq prev
    have lt := a.valid _ (Mem.perm_valid_block _ _ _ _ _ prev)
    rw [eq] at lt
    exact Nat.lt_irrefl _ lt
  refine ⟨fun b ok => valid b (a.valid b ok),
    uniq.sublist (List.filter_sublist.append_right _),?_,?_,fun cap => ⟨?_,a.bounded bound cap⟩⟩
  · intro x
    rw [List.mem_append,member region,List.mem_filter,a.live_iff]
    constructor
    · rintro (⟨⟨here,absent⟩,ok⟩|⟨eq,here⟩)
      · exact ⟨(same _ here).mpr ok,absent⟩
      exact ⟨here,fresh _ eq⟩
    rintro ⟨here,absent⟩
    by_cases eq : x.1 = m.nextblock
    · exact .inr ⟨eq,here⟩
    have prev := other _ here eq
    exact .inl ⟨⟨prev,absent⟩,(same _ prev).mp here⟩
  · simp only [List.length_append,addresses,List.length_map,List.length_range]
    exact Nat.le_trans (Nat.add_le_add_right (List.length_filter_le _ _) _) (Nat.le_max_right _ _)
  intro fits
  apply Nat.max_le.mpr
  refine ⟨(a.peak _).mp (fun x hx => fits x (List.mem_append_left _ hx)),?_⟩
  obtain ⟨u,hu,new,held⟩ := overlap
  have enough := fits u (List.mem_append_right _ hu) _ uniq (by
    intro x hx
    rcases List.mem_append.mp hx with prior | added
    · exact ⟨held x prior,((a.live_iff x).mp prior).2⟩
    obtain ⟨eq,here⟩ := (member new x).mp added
    exact ⟨here,fresh _ eq⟩)
  simpa only [List.length_append,addresses,List.length_map,List.length_range] using enough

/-- A fresh grant keeps every old address through exit. -/
theorem Account.grant (a : Account base xs m bs p)
    (path : Actual xi g s ys t) (start : memoryOf s = m) (stop : memoryOf t = after)
    (region : Region after m.nextblock n)
    (same : Mem.unchanged_on (Other m.nextblock) m after)
    (other : ∀ x, live after x → x.1 ≠ m.nextblock → live m x)
    (bound : Fits m ys (n+8)) :
    Account base (xs ++ ys) after (bs ++ addresses m.nextblock n) (max p (bs.length + (n+8))) := by
  have held : ∀ x, live m x → live after x := by
    intro x here
    have lt := Mem.perm_valid_block _ _ _ _ _ here
    exact (same.unchanged_on_perm _ _ _ _ (away x here) lt).mp here
  rcases path.endpoint with rfl | ⟨tr,mem⟩
  · have lt := region.valid
    rw [← stop,start] at lt
    exact False.elim (Nat.lt_irrefl _ lt)
  have overlap : Region (memoryOf t) m.nextblock n ∧ ∀ x ∈ bs, live (memoryOf t) x := by
    rw [stop]
    exact ⟨region,fun x hx => held x ((a.live_iff x).mp hx).1⟩
  have all : bs.filter (fun _ => true) = bs := List.filter_eq_self.mpr (fun _ _ => rfl)
  simpa only [all] using a.grantKeeping (fun _ => true)
    (fun b => Mem.valid_block_unchanged_on _ _ _ b same) region
    (fun x h => iff_of_true (held x h) rfl) other ⟨(tr,t),mem,overlap⟩ bound

def survivors (b : block) (bs : List Address) := bs.filter (fun x => decide (x.1 ≠ b))

open LeanC.Contracts.Allocation (observe reserved)

/-- Realizes describes source generations only. Each tracked byte must
belong to one of them to infer overlap from the Grant observation. -/
def Tracked (h : CHeap scalarTarget) (ids : Blocks) (bs : List Address) : Prop :=
  ∀ x ∈ bs, ∃ j r, h.lookup j = some r ∧ x ∈ addresses (ids j) (payload scalarTarget r)

section
variable {h h' : CHeap scalarTarget} {ids : Blocks} {r : CAllocationRequest ScalarDecl}

theorem Tracked.empty : Tracked h ids [] := by simp [Tracked]

theorem Tracked.release (tracked : Tracked h ids bs) (old : CDynamicMemoryBlock h r) :
    Tracked (h.free old) ids (survivors (ids old.id) bs) := by
  intro x hx
  obtain ⟨prior,ne⟩ := List.mem_filter.mp hx
  obtain ⟨j,req,found,inside⟩ := tracked x prior
  have away : j ≠ old.id := by
    intro eq
    obtain ⟨_,_,rfl⟩ := List.mem_map.mp inside
    exact of_decide_eq_true ne (congrArg ids eq)
  exact ⟨j,req,(h.free_other old away).trans found,inside⟩

/-- The same lookup equation comes from lookup_after on a fresh grant
or on a resize with the old generation removed. -/
theorem Tracked.grant (tracked : Tracked h ids bs) (b : block)
    (lookup : ∀ j, h'.lookup j = if j = h.nextId then some r else h.lookup j) :
    Tracked h' (install ids h.nextId b) (bs ++ addresses b (payload scalarTarget r)) := by
  intro x hx
  rcases List.mem_append.mp hx with prior | added
  · obtain ⟨j,req,found,inside⟩ := tracked x prior
    have before : j ≠ h.nextId := Nat.ne_of_lt (CDynamicMemoryBlock.id_lt_next
      (heap := h) (r := req) ⟨j,found⟩)
    refine ⟨j,req,by rw [lookup,ite_eq_right before]; exact found,?_⟩
    unfold install
    erw [ite_eq_right before]
    exact inside
  refine ⟨h.nextId,r,by rw [lookup,ite_eq_left rfl],?_⟩
  unfold install
  erw [ite_eq_left rfl]
  exact added

end

/-- Resize needs the entire previous live set at reservation. At exit
exactly the retired generation has disappeared from that set. The frame
of tracked source addresses is available again for the next resize. -/
theorem Account.resize {h h' : CHeap scalarTarget} {ids : Blocks} {contents : Contents}
    {prev d : ScalarDecl} {old count : Int} {reply : CAllocatorReply}
    {original : CDynamicMemoryBlock h ⟨prev,old⟩} {ref : CDynamicMemoryBlock h' ⟨d,count⟩}
    {out : CAllocationResult (.resize original) ⟨d,count⟩ reply h'}
    (a : Account base xs m bs p) (tracked : Tracked h ids bs)
    (path : Actual xi g s ys t) (start : memoryOf s = m)
    (got : out.block? = some ref) (corr : Corresponds h ids m d (observe out) ys t)
    (result : Resize.Result ids contents m original ref (memoryOf t)) :
    let bytes := offset d count.toNat
    let kept := survivors (ids original.id) bs ++ addresses m.nextblock bytes
    Account base (xs ++ ys) (memoryOf t) kept (max p (bs.length + (bytes+8))) ∧
      Tracked h' (install ids h.nextId m.nextblock) kept := by
  intro bytes kept
  have new : Region (memoryOf t) (install ids h.nextId m.nextblock ref.id) bytes :=
    result.world.live _ _ ref.live
  rw [result.fresh] at new
  have granted : (observe out).installed = some ref.id := by unfold observe; erw [got]; rfl
  have amount : reserved (observe out) = count.toNat := by unfold reserved; rw [granted]; rfl
  have bound : Fits m ys (bytes+8) := by
    rw [corr.1,AllocationHistory.peak,amount,granted]
    exact Nat.le_refl _
  have exit : Extra m (memoryOf t) (bytes+8) := by
    rcases path.endpoint with rfl | ⟨tr,mem⟩
    · rw [start] at new
      exact (Nat.lt_irrefl _ new.valid).elim
    exact bound (tr,t) mem
  constructor
  · apply a.grantKeeping (fun x => decide (x.1 ≠ ids original.id))
      (fun b => Mem.valid_block_unchanged_on _ _ _ b result.untouched)
      new _ (saturated new exit) _ bound
    · intro x here
      rw [decide_eq_true_eq]
      have lt := Mem.perm_valid_block _ _ _ _ _ here
      exact ⟨fun live' eq => result.gone x.2 .Cur .Nonempty (by rw [← eq]; exact live'),
        fun other => (result.untouched.unchanged_on_perm _ _ _ _ ⟨away x here,other⟩ lt).mp here⟩
    · rcases corr.2.2 with ⟨none',_⟩ | grant
      · rw [granted] at none'; contradiction
      obtain ⟨_,pre,tail,frame,acquired,rfl,_,region,world,_⟩ := grant
      rw [amount] at region
      refine ⟨(E0,.Returnstate (.Vptr m.nextblock Ptrofs.zero) frame acquired),
        List.mem_append_right _ (List.mem_cons_of_mem _ (List.mem_cons_self ..)),region,?_⟩
      intro x hx
      obtain ⟨j,r,found,inside⟩ := tracked x hx
      exact ((member (world.live j r found) x).mp inside).2
  · exact (tracked.release original).grant m.nextblock (out.lookup_after got)

private theorem Account.noGrowth (a : Account base xs m bs p) (bound : Fits m ys 0) :
    ∀ cap, Fits base (xs ++ ys) cap ↔ p ≤ cap :=
  fun cap => ⟨fun fits => (a.peak _).mp (fun x hx => fits x (List.mem_append_left _ hx)),
    fun le => a.bounded bound cap (Nat.max_le.mpr ⟨le,Nat.le_trans a.covered le⟩)⟩

/-- A guard refusal preserves the entire account for both kinds of request. -/
theorem Account.refusal {h : CHeap scalarTarget} {ids : Blocks} {d : ScalarDecl}
    {obs : LeanC.Contracts.Allocation.Observation} (a : Account base xs m bs p)
    (corr : Corresponds h ids m d obs ys t) (none' : obs.installed = none) :
    Account base (xs ++ ys) (memoryOf t) bs p := by
  rcases corr.2.2 with ⟨_,_,same,_⟩ | grant
  · rw [same]
    refine ⟨a.valid,a.unique,a.live_iff,a.covered,a.noGrowth ?_⟩
    rw [corr.1,AllocationHistory.peak,none']
    exact Nat.le_refl _
  rw [grant.1] at none'
  contradiction

/-- Freeing an arbitrarily chosen block removes exactly its contribution
relative to entry. It cannot lower the peak reached earlier. -/
theorem Account.release (a : Account base xs m bs p)
    (same : Mem.unchanged_on (Other b) m after) (gone : Dead after b)
    (none : Extra m after 0) (bound : Fits m ys 0) :
    Account base (xs ++ ys) after (survivors b bs) p := by
  refine ⟨fun b ok => Mem.valid_block_unchanged_on _ _ _ _ same (a.valid b ok),
    a.unique.sublist List.filter_sublist,?_,Nat.le_trans (List.length_filter_le _ _) a.covered,?_⟩
  · intro x
    simp only [survivors,List.mem_filter,decide_eq_true_eq,a.live_iff]
    constructor
    · rintro ⟨⟨here,absent⟩,ne⟩
      exact ⟨(same.unchanged_on_perm _ _ _ _ ne
        (Mem.perm_valid_block _ _ _ _ _ here)).mp here,absent⟩
    rintro ⟨here,absent⟩
    refine ⟨⟨?_,absent⟩,fun eq => gone x.2 .Cur .Nonempty (by rw [← eq]; exact here)⟩
    apply Classical.byContradiction
    intro no
    have bad := none [x] (by simp) (by simp [here,no])
    exact Nat.not_succ_le_zero _ bad
  · exact a.noGrowth bound

private theorem Account.tick (a : Account base xs m bs p) (u : state) (same : memoryOf u = m) :
    Account base (xs ++ [(E0,u)]) m bs p := by
  have bound : Fits m [(E0,u)] 0 := by
    intro x hx
    cases List.mem_singleton.mp hx
    rw [show memoryOf (E0,u).2 = m from same]
    exact Extra.same _
  exact ⟨a.valid,a.unique,a.live_iff,a.covered,a.noGrowth bound⟩

private theorem cleared : survivors b (addresses b n) = [] := by
  apply List.filter_eq_nil_iff.mpr
  intro x hx
  obtain ⟨_,_,rfl⟩ := List.mem_map.mp hx
  simp

open Examples.NativeAdmission (Input request response decision code slots bindings monitored rules)
open Examples.NativeHeap (element)

variable {i : Input} {h : CHeap scalarTarget} {ids : Blocks} {contents : Contents}
    {le : temp_env} {fn : function} {k : cont}

/-- Bind the prepared release to the allocation's actual result temporary. -/
abbrev scope := slots ++ [CInt32Type,CInt32Type,CPointerType element.type]
def saved : CVarRef (ScopedDraft scope) (CPointerType element.type) := ⟨5,rfl⟩
theorem ready : PreparedRelease (CExpr.constantLimits scope) saved :=
  prepareRelease _ saved
def dropCode := (ready.deliver .nil).val

private theorem one (account : Account base xs m [] p) (on : decision i ≠ 0)
    (world : Realizes h ids m) (agree : Agrees h contents ids m)
    (init : IntegerMatches ((bindings i).inScope slots) le) :
    let n := offset element i.1.val.toNat
    Total xi allocatorGlobals (.State fn code k empty_env le m) fun ys last =>
      ys.length ≤ 6 ∧ events ys = E0 ∧
      ∃ h' : CHeap scalarTarget, ∃ r : CDynamicMemoryBlock h' (request i),
        h'.liveCells = h.liveCells + i.1.val.toNat ∧
        ∃ ids' contents' next after,
        last = .State fn .Sskip k empty_env next after ∧
        Realizes h' ids' after ∧ Agrees h' contents' ids' after ∧
        IntegerMatches ((bindings i).inScope slots) next ∧
        PTree.get (resultId slots) next = some (.Vptr (ids' r.id) Ptrofs.zero) ∧
        ids' r.id = m.nextblock ∧
        Account base (xs ++ ys) after (addresses m.nextblock n) (max p (n+8)) := by
  intro n
  obtain ⟨h',out⟩ := h.allocate .fresh (request i) (response i)
  obtain ⟨_,_,exec⟩ := AllocationHistory.fresh (xi := xi) (fn := fn) (k := k)
    (ge := allocatorGlobals) (e := empty_env)
    monitored rules i world @agree out init (fun _ => ⟨rfl,tempId 0,rfl,rfl⟩)
  apply Total.weaken exec
  rintro ys _ ⟨⟨path,⟨next,after,rfl,post⟩,_⟩,cost⟩
  obtain ⟨ref,got⟩ := (monitored.decision.agrees i out).mp on
  rcases post with ⟨r,ok,silent,rfl,new,match',same,other,_⟩ | ⟨absent,_⟩
  · let mapped := install ids h.nextId m.nextblock
    have block : mapped r.id = m.nextblock := by
      unfold mapped install
      erw [ite_eq_left (out.fresh_generation ok).1]
    refine ⟨cost.1,silent,h',r,?_,mapped,_,_,after,rfl,new,match',?_,PTree.gss ..,block,?_⟩
    · rw [monitored.live i out,cells,ite_eq_right on]
    · intro j kind z found
      erw [PTree.gso _ _ (result_fresh (bindings i) slots j kind z found)]
      exact init _ _ _ found
    · have reg : Region after (mapped r.id) n := new.live _ _ r.live
      rw [block] at reg
      have fit : Fits m ys (n+8) := by
        have space := cost.2.1.space
        change Fits m ys (max (n+8) 0) at space
        exact space
      simpa only [List.nil_append,List.length_nil,Nat.zero_add] using
        account.grant path rfl (show memoryOf (state.State fn .Sskip k empty_env _ after) = after from rfl)
          reg same (fun x hx ne => other x hx (fun e => ne (e.trans block))) fit
  · rw [got] at absent
    contradiction

/-- The same granted U16 request on both sides of a prepared free.
This is a test of statement composition in the allocator environment.
The peak counts bytes above entry. Source cells go from zero to k, back
to zero and finally to k, with a different block at the second grant. -/
theorem reuse (on : decision i ≠ 0) (m : mem) (xi : ExternalCalls) (fn : function) (k : cont) :
    let n := offset element i.1.val.toNat
    let start := state.State fn (.Ssequence code (.Ssequence dropCode code)) k empty_env
      (Examples.NativeAdmission.inputs i) m
    Total xi allocatorGlobals start fun xs last =>
      Actual xi allocatorGlobals start xs last ∧ events xs = E0 ∧
      Budget start xs last 19 (n+8) (n+8) ∧
      (∀ cap, Fits m xs cap ↔ n+8 ≤ cap) ∧
      ∃ pre post v, let mid := memoryOf v
        xs = pre ++ (E0,v) :: post ∧ Dead mid m.nextblock ∧ Extra m mid 0 ∧
        Account m (pre ++ [(E0,v)]) mid [] (n+8) ∧
        Account m xs (memoryOf last) (addresses mid.nextblock n) (n+8) ∧
        m.nextblock ≠ mid.nextblock ∧
        ∃ h₁ : CHeap scalarTarget, ∃ r : CDynamicMemoryBlock h₁ (request i),
          h₁.liveCells = i.1.val.toNat ∧ (h₁.free r).liveCells = 0 ∧
          ∃ h₂ : CHeap scalarTarget, ∃ ids, h₂.liveCells = i.1.val.toNat ∧ Realizes h₂ ids (memoryOf last) := by
  intro n start
  apply Total.record
  let le := Examples.NativeAdmission.inputs i
  let s := state.State fn code (.Kseq (.Ssequence dropCode code) k) empty_env le m
  refine Total.step ⟨E0,s,(Main.begin_sequence ..).mpr ⟨rfl,rfl⟩⟩ ?_
  intro tr tmp step
  obtain ⟨rfl,rfl⟩ := (Main.begin_sequence ..).mp step
  have left := one (fn := fn) (k := .Kseq (.Ssequence dropCode code) k) (xi := xi)
    ((empty m).tick s rfl) on
    (Realizes.empty (target := scalarTarget) (fun _ => m.nextblock) m)
    (@Agrees.empty _ (fun _ => m.nextblock) m)
    (IntegerBindings.restrict (Examples.NativeAdmission.inputs_match i) slots)
  apply Total.thenDo left
  rintro ys _ ⟨lenY,silentY,h₁,r,cells₁,ids,contents,le',after,rfl,world,agree,init,ptr,block,first⟩
  let t := state.State fn (.Ssequence dropCode code) k empty_env le' after
  refine Total.step ⟨E0,t,(Main.resume_sequence ..).mpr ⟨rfl,rfl⟩⟩ ?_
  intro tr tmp step
  obtain ⟨rfl,rfl⟩ := (Main.resume_sequence ..).mp step
  let u := state.State fn dropCode (.Kseq code k) empty_env le' after
  refine Total.step ⟨E0,u,(Main.begin_sequence ..).mpr ⟨rfl,rfl⟩⟩ ?_
  intro tr tmp step
  obtain ⟨rfl,rfl⟩ := (Main.begin_sequence ..).mp step
  obtain ⟨_,_,free⟩ := AllocationHistory.release (xi := xi) (ge := allocatorGlobals)
    (fn := fn) (k := .Kseq code k) (e := empty_env) (le := le')
    ready .nil r world @agree ⟨rfl,tempId 1,rfl,rfl⟩ ptr
  apply Total.thenDo free
  rintro zs _ ⟨⟨_,⟨leNext,mid,rfl,silentZ,eq,kept,match',gone,none,same⟩,_⟩,cost⟩
  subst leNext
  let v := state.State fn code k empty_env le' mid
  refine Total.step ⟨E0,v,(Main.resume_sequence ..).mpr ⟨rfl,rfl⟩⟩ ?_
  intro tr tmp step
  obtain ⟨rfl,rfl⟩ := (Main.resume_sequence ..).mp step
  rw [block] at same gone
  have quiet : Fits after zs 0 := cost.2.1.space
  have reset := (((first.tick t rfl).tick u rfl).release same gone none quiet).tick v rfl
  erw [cleared,Nat.zero_max] at reset
  have retired := kept.valid r.id r.id_lt_next
  rw [block] at retired
  have total := one (fn := fn) (k := k) (xi := xi) reset on kept @match' init
  apply Total.weaken total
  rintro ws _ ⟨lenW,silentW,h₂,_,cells₂,finalIds,_,_,_,rfl,finalWorld,_,_,_,_,account⟩
  rw [Nat.max_self] at account
  have zero : (h₁.free r).liveCells = 0 := by
    have loss : (h₁.free r).liveCells + i.1.val.toNat = h₁.liveCells :=
      CHeap.free_size r (fun r => r.count.toNat)
    change h₁.liveCells = 0 + i.1.val.toNat at cells₁
    omega
  erw [zero,Nat.zero_add] at cells₂
  change h₁.liveCells = 0 + i.1.val.toNat at cells₁
  rw [Nat.zero_add] at cells₁
  simp only [List.cons_append,List.append_assoc,List.nil_append] at account reset
  refine ⟨?_,⟨?_,(account.peak _).mpr (Nat.le_refl _),?_⟩,account.peak,
    (E0,s) :: (ys ++ (E0,t) :: (E0,u) :: zs),ws,v,?_,gone,(reset.exit 0).mpr (Nat.le_refl _),
    ?_,account,?_,h₁,r,cells₁,zero,h₂,finalIds,cells₂,finalWorld⟩
  · simp only [events,events_append,silentY,silentZ,silentW]
    rfl
  · have lenZ : zs.length ≤ 3 := cost.1
    simp only [List.length_cons,List.length_append]
    omega
  · apply (account.exit _).mpr
    simp [addresses,n]
  · simp [List.append_assoc,s,t,u,v,le]
  · simp only [List.cons_append,List.append_assoc]
    exact reset
  · intro eq
    rw [eq] at retired
    exact Nat.lt_irrefl _ retired

/-- The two schedules use identical allocations. Taking the maximum
of their local peaks misses overlap, and summing misses reuse. -/
theorem schedules (on : decision i ≠ 0) (m : mem) (xi : ExternalCalls) (fn : function) (k : cont) :
    let size := i.1.val.toNat * 2 + 8
    let start := fun c => state.State fn (.Ssequence code c) k empty_env
      (Examples.NativeAdmission.inputs i) m
    ∃ xs ys s t, Actual xi allocatorGlobals (start code) xs s ∧
      Actual xi allocatorGlobals (start (.Ssequence dropCode code)) ys t ∧
      (∀ cap, Fits m xs cap ↔ size + size ≤ cap) ∧
      (∀ cap, Fits m ys cap ↔ size ≤ cap) ∧
      ¬ Fits m xs size ∧ Fits m ys size := by
  intro size start
  obtain ⟨_,_,_,_,_,run⟩ := TestAllocationSequenceHistory.twice on m xi fn k
  obtain ⟨xs,s,_,left,_,_,high,_⟩ := run.execution
  obtain ⟨ys,t,_,right,_,_,low,_⟩ := (reuse on m xi fn k).execution
  refine ⟨xs,ys,s,t,left,right,high,low,?_,(low _).mpr (Nat.le_refl _)⟩
  intro tooSmall
  have wrong : size + size ≤ size := (high _).mp tooSmall
  unfold size at wrong
  omega

end TestAllocationLifetimeHistory
