import LeanC.Emit
import LeanC.Verification
import LeanC.Complexity.BigO

/-!
# An input-dependent, proof-carrying C99 translation unit

For each hosted argument count and allocation reply, the decoded output
has the specified main return value, statement count, peak live payload and zero
live bytes at exit. The allocation request comes from the scoped count.
-/
namespace Examples.ScopedAllocation
open LeanC LeanC.C99

def argcRef : CVarRef MainScope CInt32Type := ⟨0, rfl⟩
def argcExpr : CExpr MainScope CInt32Type := .var argcRef
def byteExpr : CExpr MainScope CInt32Type :=
  .binop CModOp.mod argcExpr (.lit (.intLit .I32 true 127 rfl) rfl)

def body : List MainStmt :=
  [.ignoreArgv, .ifNonpositiveReturn argcExpr 0, .mallocBytes argcExpr, .ifNullReturn 127,
   .storeFirst byteExpr, .loadFirst, .release, .returnAnswer]

private theorem argFits (n : Nat) (hn : n ≤ intMax) : intFits .I32 true (n : Int) = true := by
  simp [intFits, intMinMax, intMax] at *
  omega

def bindings (n : Nat) (hn : n ≤ intMax) : I32Bindings MainScope :=
  I32Bindings.empty.set argcRef n (argFits n hn)

theorem reads_argc (n : Nat) (hn : n ≤ intMax) :
    I32EvaluatesIn (bindings n hn) argcExpr n := .var argcRef (by rfl)

theorem evaluates_byte (n : Nat) (hn : n ≤ intMax) :
    I32EvaluatesIn (bindings n hn) byteExpr (n % 127 : Nat) := by
  have divFits := argFits (n / 127) (Nat.le_trans (Nat.div_le_self ..) hn)
  have remFits := argFits (n % 127) (Nat.le_trans (Nat.mod_le ..) hn)
  exact .rem (reads_argc n hn) (.literal rfl) ⟨by decide, divFits⟩ remFits

def byteTarget : CAllocationTarget Unit where
  sizeMax := intMax
  layout _ := some ⟨1, 1, by decide, by decide, by decide⟩

def request (n : Nat) (hn : n ≤ intMax) :=
  evaluatedI32RequestIn (fun _ => ()) (CHeap.empty byteTarget)
    (selector := .lit (.intLit .I32 true 0 rfl) rfl) (count := argcExpr)
    (.literal rfl) (reads_argc n hn)

theorem allocated_extent (n : Nat) (hn : n ≤ intMax) (reply : CAllocatorReply) :
    let allocation := (request n hn).allocate .fresh reply
    allocation.2.block?.isSome = (decide (0 < n) && reply n 1) ∧
      ∀ b : CDynamicMemoryBlock allocation.1 (request n hn).request,
        allocation.2.block? = some b →
          allocation.1.lookup b.id = some ⟨(), (n : Int)⟩ ∧
          (allocation.1.free b).lookup b.id = none := by
  dsimp only
  constructor
  · change ((CHeap.empty byteTarget).allocate .fresh ⟨(), (n : Int)⟩ reply).2.block?.isSome = _
    generalize he : (CHeap.empty byteTarget).allocate .fresh ⟨(), (n : Int)⟩ reply = pair
    obtain ⟨after, outcome⟩ := pair
    cases outcome with
    | negative h => change (n : Int) < 0 at h; omega
    | empty h =>
      change (n : Int) = 0 at h
      have : n = 0 := by omega
      subst n
      rfl
    | unsupported _ h => cases h
    | oversized _ l hl exceeds =>
      cases hl
      exact (Nat.not_lt_of_ge hn (by simpa [byteTarget] using exceeds)).elim
    | failed p h =>
      obtain ⟨l, hl, _, _⟩ := p
      cases hl
      simp [CPreparedAllocation.bytes] at h
      simp [CAllocationResult.block?, h]
    | allocated p h =>
      obtain ⟨l, hl, pos, _⟩ := p
      cases hl
      change (0 : Int) < n at pos
      have positive : 0 < n := by omega
      simp [CPreparedAllocation.bytes] at h
      simp [CAllocationResult.block?, h, positive]
  · intro b _
    exact ⟨b.live, CHeap.free_dead _ b⟩

/-- The specification counts C statements and live payload bytes. Failure
returns 127, disjoint from every successful stored byte. -/
def spec (n : Nat) (reply : CAllocatorReply) : Observation :=
  if n = 0 then ⟨0, 2, 0, 0⟩
  else if reply n 1 then ⟨n % 127, 8, n, 0⟩
  else ⟨127, 4, 0, 0⟩

private def instructions : List Stmt :=
  [.ignoreArgv, .ifNonpositiveReturn (.atom .argc) 0, .mallocBytes (.atom .argc), .ifNullReturn 127,
   .storeFirst (.rem .argc (.constant 127)), .loadFirst, .release, .returnAnswer]

/-- Kernel reduction checks the decoder on the actual translation unit, including its end. -/
theorem decodes : decode (renderMain body) = some instructions := by rfl

private theorem execution (n : Nat) (hn : n ≤ intMax) (reply : CAllocatorReply) :
    run n reply instructions {} = some (spec n reply) := by
  by_cases empty : n = 0
  · subst n
    rfl
  · have positive : 0 < n := Nat.pos_of_ne_zero empty
    have byte : n % 127 < 256 := Nat.lt_trans (Nat.mod_lt _ (by decide : 0 < 127)) (by decide)
    cases grant : reply n 1 <;>
      simp [guard, instructions, run, step, Expr.value, Atom.value, State.liveBytes, spec, hn,
        positive, empty, grant, Nat.mod_eq_of_lt byte]

theorem source_correct : Meets spec (renderMain body) :=
  ⟨instructions, decodes, execution⟩

def artifact := emitCertifiedMain body spec source_correct

theorem resource_bounds (n : Nat) (reply : CAllocatorReply) :
    (spec n reply).steps ≤ 8 ∧ (spec n reply).peakBytes ≤ n ∧ (spec n reply).liveAtExit = 0 := by
  simp only [spec]
  split <;> first | split <;> simp | simp

/-- The observed peak of the emitted C coincides with the byte extent of the
typed heap request. The same run meets the time bound and releases its payload. -/
theorem certified_execution (n : Nat) (hn : n ≤ intMax) (reply : CAllocatorReply) :
    let allocation := (request n hn).allocate .fresh reply
    observe artifact.val n reply = some (spec n reply) ∧
    (spec n reply).peakBytes = (if allocation.2.block?.isSome then n else 0) ∧
    (spec n reply).steps ≤ 8 ∧ (spec n reply).liveAtExit = 0 := by
  refine ⟨artifact.property.observes hn reply, ?_, (resource_bounds n reply).1,
    (resource_bounds n reply).2.2⟩
  rw [(allocated_extent n hn reply).1]
  cases n with
  | zero => rfl
  | succ k => cases h : reply (k+1) 1 <;> simp [spec, h]

/-- On a successful request the value returned by the emitted source is
exactly the value of the Lean expression, including the byte store and load. -/
theorem returns_expr_value {n : Nat} (hn : n ≤ intMax) (positive : 0 < n)
    {reply : CAllocatorReply} (grant : reply n 1 = true)
    {v : Int} (value : I32EvaluatesIn (bindings n hn) byteExpr v) :
    (observe artifact.val n reply).map (fun out => (out.result : Int)) = some v := by
  rw [value.unique (evaluates_byte n hn), artifact.property.observes hn reply]
  simp [spec, Nat.ne_of_gt positive, grant]

theorem time_O1 (reply : CAllocatorReply) :
    BigO (fun n => (spec n reply).steps) (fun _ => 1) :=
  BigO.const_le_one _ (fun n => (resource_bounds n reply).1)

theorem peak_linear (reply : CAllocatorReply) :
    BigO (fun n => (spec n reply).peakBytes) id := by
  refine ⟨1, 0, fun n _ => ?_⟩
  simpa using Nat.le_trans (resource_bounds n reply).2.1 (Nat.le_max_left n 1)

end Examples.ScopedAllocation
