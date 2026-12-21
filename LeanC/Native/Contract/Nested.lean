import LeanC.Native.Contract.WriteHistory

/-! Recover a table writer's history inside the existing Clight sequence.
The caller may have arbitrary code following the invocation. -/
namespace LeanC.Native.WriteHistory
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native.Static LeanC.Native.Resource
open LeanC.Contracts.Table
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- A caller has left the callee frame even if it is itself nested. -/
private theorem depth (k : cont) : sizeOf (call_cont k) ≤ sizeOf k := by
  induction k <;> simp [call_cont] <;> omega

/-- Inspect the actual sequence and dispatch transitions. Match the caller's
saved environment, destination and continuation, then isolate the body
through its first return. No source write list is used to find the cut. -/
def Nested (xi : ExternalCalls) (ge : genv) (lit : CheckedStaticLiteral) (b : block)
    (xs : History) (last : state) (js : List (Cell lit)) : Prop :=
  match xs with
  | (_, .State f (.Scall dst _ _) k e le m) :: (_, .Callstate fd [] frame before) :: tail =>
    frame = .Kcall dst f e le k ∧ before = m ∧
    Segment xi ge lit b frame (.Callstate fd [] frame before) tail last js
  | _ => False

section
variable {lit : CheckedStaticLiteral} {ge : genv} {b : block}
    {xi : ExternalCalls} {table id : ident}
    {u : Contents lit → Contents lit} {o : Contents lit → Int} {body : Returning lit u o}
    {s : Contents lit} {m after : mem} {xs : History} {need : SourceRequirement}
    {fn : function} {dst : Option ident} {rest : statement} {k : cont}
    {e : env} {le out : temp_env}

/-- Any terminating sequence starting with a linked invocation has the
exact advertised writes in that call. Later statements are unrestricted. -/
theorem nested_iff (ready : Admitted body need)
    (link : Resolves ge e id (.Internal (Copy.fn ready table)) [] (intType .s32))
    (init : Initialized ge table lit.source m b s)
    (path : Actual xi ge
      (.State fn (.Ssequence (callCode dst id [] (intType .s32) []) rest) k e le m)
      xs (.State fn .Sskip k e out after)) (js : List (Cell lit)) :
    Nested xi ge lit b xs (.State fn .Sskip k e out after) js ↔ js = destinations body.action := by
  obtain _ | ⟨⟨tr,t⟩,ys⟩ := xs
  · cases (show state.State .. = state.State .. from path)
  obtain ⟨edge,tail⟩ := path
  obtain ⟨rfl,rfl⟩ := (Main.begin_sequence _ _ _ _ _ _ _ _ _ _ _).mp edge
  obtain _ | ⟨⟨tr,t⟩,zs⟩ := ys
  · cases (show state.State .. = state.State .. from tail)
  obtain ⟨step,more⟩ := tail
  obtain ⟨rfl,rfl⟩ := (resolved_entry link ExactArgs.nil xi fn _ dst _ _).mp step
  have away : ¬ Within (.Kcall dst fn e le (.Kseq rest k)) (.State fn .Sskip k e out after) := by
    intro same
    have size := depth k
    rw [show call_cont k = .Kcall dst fn e le (.Kseq rest k) from same] at size
    simp at size
    omega
  have recorded := segment_iff ready init rfl away more js
  exact ⟨fun h => recorded.mp h.2.2,fun eq => ⟨rfl,rfl,recorded.mpr eq⟩⟩

end

variable {lit : CheckedStaticLiteral} {ge : genv} {b : block}
    {xi : ExternalCalls} {xs ys : History} {start mid last : state}
    {js other : List (Cell lit)} {frame : cont}

private theorem append_actual (p : Actual xi ge start xs mid) (q : Actual xi ge mid ys last) :
    Actual xi ge start (xs ++ ys) last := by
  induction xs generalizing start with
  | nil => exact (show start = mid from p).symm ▸ q
  | cons x xs ih =>
    obtain ⟨_,_⟩ := x
    exact ⟨p.1,ih p.2⟩

theorem Segment.append (first : Segment xi ge lit b frame start xs mid js)
    (later : Actual xi ge mid ys last) : Segment xi ge lit b frame start (xs ++ ys) last js := by
  obtain ⟨inside,v,m,tail,rfl,within,path,suffix,log⟩ := first
  exact ⟨inside,v,m,tail ++ ys,List.append_assoc ..,within,path,append_actual suffix later,log⟩

/-- Appending further caller steps preserves the first invocation, even
if the appended code contains other assignments and calls. -/
theorem Nested.append_iff (first : Nested xi ge lit b xs mid js)
    (later : Actual xi ge mid ys last) :
    Nested xi ge lit b (xs ++ ys) last other ↔ other = js := by
  unfold Nested at first ⊢
  split at first
  · obtain ⟨rfl,rfl,body⟩ := first
    have whole := body.append later
    exact ⟨fun h => Segment.unique h.2.2 whole,fun eq => ⟨rfl,rfl,eq.symm ▸ whole⟩⟩
  · contradiction

end LeanC.Native.WriteHistory
