import LeanC.Native.ResourceLaw

namespace LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (trace E0 Eapp)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Smallstep (starN)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq (Z)
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- One proof of composition per resource type in the existing RStore.
Fix the interpretation before checking operands, so their meanings cannot
change while combining their bounds. -/
inductive Rules : List Type → Type 1 where
  | nil : Rules []
  | cons {R : Type} {Rs : List Type} [CResourceType R] [CResource R]
      (law : Law R) (rest : Rules Rs) : Rules (R :: Rs)

namespace Rules

variable {Rs : List Type}

def seq : {Rs : List Type} → Rules Rs → RStore Rs → RStore Rs → RStore Rs
  | _, .nil, .nil, .nil => .nil
  | _, @Rules.cons _ _ _ _ _ rest, .cons v vs, .cons w ws =>
    .cons (CResource.seqCombine v w) (rest.seq vs ws)

def join : {Rs : List Type} → Rules Rs → RStore Rs → RStore Rs → RStore Rs
  | _, .nil, .nil, .nil => .nil
  | _, @Rules.cons _ _ _ _ _ rest, .cons v vs, .cons w ws =>
    .cons (CResource.branchCombine v w) (rest.join vs ws)

def Holds : {Rs : List Type} → Rules Rs → RStore Rs → Nat → state → History → state → Prop
  | _, .nil, .nil, _, _, _, _ => True
  | _, @Rules.cons _ _ _ _ law rest, .cons v vs, size, s, xs, t =>
    law.holds v size s xs t ∧ rest.Holds vs size s xs t

variable {rules : Rules Rs} {a b : RStore Rs} {size : Nat} {s mid t : state} {xs ys : History}

theorem seq_sound (left : rules.Holds a size s xs mid) (right : rules.Holds b size mid ys t) :
    rules.Holds (rules.seq a b) size s (xs ++ ys) t := by
  induction rules with
  | nil => cases a; cases b; trivial
  | cons law rest ih =>
    cases a with | cons v vs =>
    cases b with | cons w ws =>
    exact ⟨law.seq v w size left.1 right.1, ih left.2 right.2⟩

theorem join_sound (h : rules.Holds a size s xs t ∨ rules.Holds b size s xs t) :
    rules.Holds (rules.join a b) size s xs t := by
  induction rules with
  | nil => cases a; cases b; trivial
  | cons law rest ih =>
    cases a with | cons v vs =>
    cases b with | cons w ws =>
    rcases h with l | r
    · exact ⟨law.branch v w size (.inl l.1), ih (.inl l.2)⟩
    · exact ⟨law.branch v w size (.inr r.1), ih (.inr r.2)⟩

/-- The extension can retrieve a particular bound using the same typed
membership witness as the source context. -/
def At {Rs : List Type} {R : Type} (rules : Rules Rs) (mem : ResMem Rs R)
    (v : R) (size : Nat) (s : state) (xs : History) (t : state) : Prop :=
  match Rs, rules, mem with
  | _, @Rules.cons _ _ _ _ law _, .head => law.holds v size s xs t
  | _, @Rules.cons _ _ _ _ _ rest, .tail h => rest.At h v size s xs t

theorem get {R : Type} (h : rules.Holds a size s xs t) (slot : ResMem Rs R) :
    rules.At slot (a.get slot) size s xs t := by
  induction slot with
  | head => cases rules; cases a; exact h.1
  | tail _ ih => cases rules; cases a; exact ih h.2

variable {xi : ExternalCalls} {ge : genv} {P Q : History → state → Prop}

def Guarantees (rules : Rules Rs) (costs : RStore Rs) (size : Nat)
    (xi : ExternalCalls) (ge : genv) (start : state) (post : History → state → Prop) : Prop :=
  Total xi ge start fun xs t => post xs t ∧ rules.Holds costs size start xs t

theorem compose (left : rules.Guarantees a size xi ge s P)
    (right : ∀ xs mid, P xs mid →
      rules.Guarantees b size xi ge mid (fun ys t => Q (xs ++ ys) t)) :
    rules.Guarantees (rules.seq a b) size xi ge s Q :=
  Total.thenDo left fun xs mid h => Total.weaken (right xs mid h.1)
    fun _ _ k => ⟨k.1, seq_sound h.2 k.2⟩

theorem choice (h : rules.Guarantees a size xi ge s P ∨ rules.Guarantees b size xi ge s P) :
    rules.Guarantees (rules.join a b) size xi ge s P := by
  rcases h with yes | no
  · exact Total.weaken yes fun _ _ k => ⟨k.1, join_sound (.inl k.2)⟩
  · exact Total.weaken no fun _ _ k => ⟨k.1, join_sound (.inr k.2)⟩

/-- Attach another context resource to the same runs. The author proves
the bound for every recorded execution satisfying the existing contract. -/
theorem extend {R : Type} [CResourceType R] [CResource R] (law : Law R) (v : R)
    (run : rules.Guarantees a size xi ge s P)
    (bound : ∀ xs t, Actual xi ge s xs t → P xs t → rules.Holds a size s xs t →
      law.holds v size s xs t) :
    (Rules.cons law rules).Guarantees (.cons v a) size xi ge s P :=
  (Total.record run).weaken fun xs t h =>
    ⟨h.2.1, bound xs t h.1 h.2.1 h.2.2, h.2.2⟩

end Rules

/-- Default resource selection. A client may extend it with Rules.cons. -/
def standard : Rules [StepCost, Storage] := .cons transitions (.cons storage .nil)

def costs (time : StepCost) (peak kept : CellCost) : RStore [StepCost, Storage] :=
  .cons time (.cons ⟨peak,kept⟩ .nil)

theorem standard_iff {time : StepCost} {peak kept : CellCost} {size s xs t} :
    standard.Holds (costs time peak kept) size s xs t ↔
      Budget s xs t (time.val size) (peak.val size) (kept.val size) := by
  constructor
  · rintro ⟨time, bytes, _⟩
    exact ⟨time,bytes.space,bytes.exit⟩
  · intro h
    exact ⟨h.time, ⟨Nat.le_refl _, h.space, h.exit⟩, trivial⟩

end LeanC.Native.Resource
