import LeanC.Contract.Observation

/-!
A dependent continuation uses the family’s own relation for completed
runs and its cost paths. The saved value can determine both the
continuation and its input and result types. Argument selection and
result projection describe values only. Their computation and any live
storage must already be charged by the pieces.
-/
namespace LeanC.Contracts

variable {I X O S E L : Type} {Y : X → Type}
    {a : Contract I X S L (List E)}
    {left : Behavior I X S (List E)}
    {writes : List E → L → Prop}
    {wa : StepCost} {ma : CellCost} {wb : X → StepCost} {mb : X → CellCost}

/-- Reuse the family's composite contract and runs. In addition to the
ordinary transfer laws, each requested relational extension needs a
proof on the composed behavior. The continuation receives the tuple
selected from the result, original input and intermediate state. Its
precondition must hold on every permitted producer run. This is where
a saved reference that ceased to be valid must be rejected.

Because `Holds` records no input sizes or cost paths, prove the path
bound alongside it. A single suffix estimate must cover every permitted
result at its actual argument size. No monotonicity or surjectivity of
the size map is needed. -/
theorem bindArguments_iff {J : X → Type}
    {b : (x : X) → Contract (J x) (Y x) S L (List E)}
    {right : (x : X) → Behavior (J x) (Y x) S (List E)}
    (select : (x : X) → I → S → J x)
    (first : Holds a writes left wa ma)
    (second : ∀ x, Holds (b x) writes (right x) (wb x) (mb x))
    (c : Contract I O S L (List E)) (whole : Behavior I O S (List E))
    (project : (x : X) → Y x → O)
    (runs : ∀ r, whole r ↔ ∃ u, ∃ v : Run (J u.result) (Y u.result) S (List E),
      left u ∧ right u.result v ∧ v.input = select u.result u.input u.final ∧ v.initial = u.final ∧
        r = ⟨u.input,u.initial,project u.result v.result,v.final,u.history ++ v.history⟩)
    (entry : c.requires = a.requires)
    (next : ∀ u, a.permits writes u → (b u.result).requires (select u.result u.input u.final) u.final)
    (split : ∀ h k j, writes (h ++ k) j → writes h j ∨ writes k j)
    (post : ∀ i s x m y t, a.ensures i s x m → (b x).ensures (select x i m) m y t →
      c.ensures i s (project x y) t)
    (frame : ∀ i s x m j, a.ensures i s x m →
      a.modifies i s j ∨ (b x).modifies (select x i m) m j → c.modifies i s j)
    (history : ∀ u (v : Run (J u.result) (Y u.result) S (List E)), a.history u →
      (b u.result).history v → v.input = select u.result u.input u.final → v.initial = u.final →
      c.history ⟨u.input,u.initial,project u.result v.result,v.final,u.history ++ v.history⟩)
    (size : I → S → Nat)
    (argument : (u : Run I X S (List E)) → J u.result → Nat)
    (work : StepCost) (space : CellCost)
    (uniform : ∀ u, a.permits writes u →
      (b u.result).time (argument u (select u.result u.input u.final)) ≤ work.val (size u.input u.initial) ∧
      (b u.result).memory (argument u (select u.result u.input u.final)) ≤ space.val (size u.input u.initial))
    (bounds : ∀ n, a.time n + work.val n ≤ c.time n ∧ max (a.memory n) (space.val n) ≤ c.memory n) :
    (Holds c writes whole (CResource.seqCombine wa work) (CResource.seqCombine ma space) ∧
      ∀ {u} {p q : CExpr.Usage}, left u →
        p.Fits (wa.val (size u.input u.initial)) (ma.val (size u.input u.initial)) →
        q.Fits ((wb u.result).val (argument u (select u.result u.input u.final)))
          ((mb u.result).val (argument u (select u.result u.input u.final))) →
        (p.seq q).Fits ((CResource.seqCombine wa work).val (size u.input u.initial))
          ((CResource.seqCombine ma space).val (size u.input u.initial))) ↔
      ∀ q ∈ c.extensions, q whole := by
  refine ⟨fun h => h.1.extensions,?_⟩
  intro extra
  constructor
  case right =>
    intro u p q actual before after
    have bound := (second u.result).bounds (argument u (select u.result u.input u.final))
    have cap := uniform u (first.permitted _ actual)
    exact before.seq (after.relax (Nat.le_trans bound.1 cap.1) (Nat.le_trans bound.2 cap.2))

  refine ⟨?_,?_,?_,?_,?_,?_,extra⟩
  · intro i s pre
    rw [entry] at pre
    obtain ⟨u,hu,rfl,rfl⟩ := first.covers i s pre
    obtain ⟨v,hv,vi,vs⟩ := (second u.result).covers _ _ (next _ (first.permitted _ hu))
    exact ⟨_,(runs _).mpr ⟨u,v,hu,hv,vi,vs,rfl⟩,rfl,rfl⟩
  · intro r hr
    obtain ⟨u,v,hu,_,_,_,rfl⟩ := (runs r).mp hr
    rw [entry]
    exact first.allowed u hu
  · intro r hr
    obtain ⟨u,v,hu,hv,vi,vs,rfl⟩ := (runs r).mp hr
    have h := (second u.result).ensures v hv
    rw [vi,vs] at h
    exact post _ _ _ _ _ _ (first.ensures u hu) h
  · intro r hr j hj
    obtain ⟨u,v,hu,hv,vi,vs,rfl⟩ := (runs r).mp hr
    apply frame _ _ _ _ _ (first.ensures u hu)
    rcases split u.history v.history j hj with one | two
    · exact .inl (first.modifies u hu j one)
    have h := (second u.result).modifies v hv j two
    rw [vi,vs] at h
    exact .inr h
  · intro r hr
    obtain ⟨u,v,hu,hv,vi,vs,rfl⟩ := (runs r).mp hr
    exact history u v (first.history u hu) ((second u.result).history v hv) vi vs
  · intro n
    exact ⟨Nat.le_trans (Nat.add_le_add_right (first.bounds n).1 _) (bounds n).1,
      Nat.le_trans (max_mono (first.bounds n).2 (Nat.le_refl _)) (bounds n).2⟩

variable {b : (x : X) → Contract I (Y x) S L (List E)}
    {right : (x : X) → Behavior I (Y x) S (List E)}

/-- Forward the original input unchanged. -/
theorem bind_iff
    (first : Holds a writes left wa ma)
    (second : ∀ x, Holds (b x) writes (right x) (wb x) (mb x))
    (c : Contract I O S L (List E)) (whole : Behavior I O S (List E))
    (project : (x : X) → Y x → O)
    (runs : ∀ r, whole r ↔ ∃ u, ∃ v : Run I (Y u.result) S (List E),
      left u ∧ right u.result v ∧ v.input = u.input ∧ v.initial = u.final ∧
        r = ⟨u.input,u.initial,project u.result v.result,v.final,u.history ++ v.history⟩)
    (entry : c.requires = a.requires)
    (next : ∀ u, a.permits writes u → (b u.result).requires u.input u.final)
    (split : ∀ h k j, writes (h ++ k) j → writes h j ∨ writes k j)
    (post : ∀ i s x m y t, a.ensures i s x m → (b x).ensures i m y t →
      c.ensures i s (project x y) t)
    (frame : ∀ i s x m j, a.ensures i s x m →
      a.modifies i s j ∨ (b x).modifies i m j → c.modifies i s j)
    (history : ∀ u (v : Run I (Y u.result) S (List E)), a.history u →
      (b u.result).history v → v.input = u.input → v.initial = u.final →
      c.history ⟨u.input,u.initial,project u.result v.result,v.final,u.history ++ v.history⟩)
    (size : I → S → Nat) (argument : Run I X S (List E) → Nat)
    (work : StepCost) (space : CellCost)
    (uniform : ∀ u, a.permits writes u →
      (b u.result).time (argument u) ≤ work.val (size u.input u.initial) ∧
      (b u.result).memory (argument u) ≤ space.val (size u.input u.initial))
    (bounds : ∀ n, a.time n + work.val n ≤ c.time n ∧ max (a.memory n) (space.val n) ≤ c.memory n) :
    (Holds c writes whole (CResource.seqCombine wa work) (CResource.seqCombine ma space) ∧
      ∀ {u} {p q : CExpr.Usage}, left u →
        p.Fits (wa.val (size u.input u.initial)) (ma.val (size u.input u.initial)) →
        q.Fits ((wb u.result).val (argument u)) ((mb u.result).val (argument u)) →
        (p.seq q).Fits ((CResource.seqCombine wa work).val (size u.input u.initial))
          ((CResource.seqCombine ma space).val (size u.input u.initial))) ↔
      ∀ q ∈ c.extensions, q whole :=
  bindArguments_iff (J := fun _ => I) (fun _ i _ => i) first second c whole project runs
    entry next split post frame history size (fun u _ => argument u) work space uniform bounds

end LeanC.Contracts
