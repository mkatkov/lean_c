import LeanC.Allocation

/-!
# Executable semantics for a small hosted C99 fragment

The decoder consumes the complete translation unit. The supported declarations
bind the argument count to `x0`, the argument vector to `x1`, a byte pointer to `p` and a loaded int to
`answer`. Arithmetic operands are nonnegative int values. The target profile
checks eight-bit bytes, the signed int range and the size_t conversion.
-/
namespace LeanC.C99

def intMax : Nat := 2147483647

inductive Atom where
  | argc
  | constant (n : Nat)
  deriving DecidableEq, Repr

inductive Expr where
  | atom (a : Atom)
  | rem (left right : Atom)
  deriving DecidableEq, Repr

inductive Statement (E : Type u) where
  | ignoreArgv
  | ifNonpositiveReturn (test : E) (code : Nat)
  | mallocBytes (size : E)
  | ifNullReturn (code : Nat)
  | storeFirst (value : E)
  | loadFirst
  | release
  | returnAnswer
  deriving DecidableEq, Repr

abbrev Stmt := Statement Expr

/-- Character-list operations allow the kernel to reduce a concrete translation
unit during certification, independently of the native string implementation. -/
private def splitAtChar (s : String) (separator : Char) : List String :=
  let rec scan (word : List Char) : List Char → List String
    | [] => [String.ofList word.reverse]
    | c :: cs => if c == separator then String.ofList word.reverse :: scan [] cs
                 else scan (c :: word) cs
  scan [] s.toList

/-- A decimal token must have canonical spelling and fit the target int.
This also excludes leading zeroes that would introduce octal notation. -/
private def decimal? (s : String) : Option Nat := do
  let n := s.toList.foldl (fun n c => n * 10 + (c.toNat - '0'.toNat)) 0
  guard (toString n == s && n ≤ intMax)
  return n

private def atom? (s : String) : Option Atom :=
  if s == "x0" then some .argc else .constant <$> decimal? s

private def between? (s left right : String) : Option String := do
  let chars := s.toList
  guard (left.toList.isPrefixOf chars && right.toList.reverse.isPrefixOf chars.reverse &&
    left.length + right.length ≤ chars.length)
  return String.ofList ((chars.drop left.length).take (chars.length - left.length - right.length))

private def expr? (s : String) : Option Expr := do
  if let some a := atom? s then return .atom a
  let inner ← between? s "(" ")"
  let [a, "%", b] := splitAtChar inner ' ' | none
  return .rem (← atom? a) (← atom? b)

private def stmt? (line : String) : Option Stmt := do
  if line == "  (void)x1;" then return .ignoreArgv
  if line == "  int answer = p[0];" then return .loadFirst
  if line == "  free(p);" then return .release
  if line == "  return answer;" then return .returnAnswer
  if let some code := between? line "  if (p == NULL) return " ";" then
    return .ifNullReturn (← decimal? code)
  if let some cond := between? line "  if (" ";" then
    let [test, "<=", "0)", "return", code] := splitAtChar cond ' ' | none
    return .ifNonpositiveReturn (← expr? test) (← decimal? code)
  if let some size := between? line "  unsigned char *p = malloc((size_t)(" "));" then
    return .mallocBytes (← expr? size)
  let value ← between? line "  p[0] = (unsigned char)(" ");"
  return .storeFirst (← expr? value)

/-- C checks declaration order and redeclarations even in unreachable statements. -/
private def declarationsOK : List Stmt → Bool → Bool → Bool
  | [], _, _ => true
  | .mallocBytes _ :: tail, p, answer => !p && declarationsOK tail true answer
  | .loadFirst :: tail, p, answer => p && !answer && declarationsOK tail p true
  | .returnAnswer :: tail, p, answer => answer && declarationsOK tail p answer
  | .ignoreArgv :: tail, p, answer | .ifNonpositiveReturn .. :: tail, p, answer =>
    declarationsOK tail p answer
  | _ :: tail, p, answer => p && declarationsOK tail p answer

/-- Recognize the supported C headers, target checks, main signature, each
statement, closing brace and end of input. -/
def decode (source : String) : Option (List Stmt) := do
  let "#include <limits.h>" :: "#include <stdint.h>" :: "#include <stdlib.h>" ::
      "#if CHAR_BIT != 8 || INT_MAX != 2147483647 || INT_MIN != (-2147483647-1) || SIZE_MAX < INT_MAX" ::
      "#error unsupported target" :: "#endif" :: "int main(int x0, char **x1) {" :: lines :=
    splitAtChar source '\n' | none
  let "" :: "}" :: body := lines.reverse | none
  let instructions ← body.reverse.mapM stmt?
  guard (declarationsOK instructions false false)
  return instructions

def Atom.value (argc : Nat) : Atom → Nat
  | .argc => argc
  | .constant n => n

def Expr.value (argc : Nat) : Expr → Option Nat
  | .atom a => some (a.value argc)
  | .rem a b =>
    if b.value argc = 0 then none else some (a.value argc % b.value argc)

inductive Pointer where
  | undeclared
  | null
  | live (bytes : Nat) (firstByte : Option (Fin 256))
  | freed
  deriving DecidableEq, Repr

structure State where
  pointer : Pointer := .undeclared
  answer : Option Nat := none
  deriving Repr

def State.liveBytes (s : State) : Nat :=
  match s.pointer with | .live bytes _ => bytes | _ => 0

inductive Control where
  | next (s : State)
  | returned (code : Nat)

/-- A null result is a permitted outcome of malloc. A new block has no
initialized byte. Unsupported or undefined actions have no execution. -/
def step (argc : Nat) (reply : CAllocatorReply) (s : State) : Stmt → Option Control
  | .ignoreArgv => some (.next s)
  | .ifNonpositiveReturn e code => do
    return if (← e.value argc) = 0 then .returned code else .next s
  | .mallocBytes e => do
    guard (s.pointer == .undeclared)
    let bytes ← e.value argc
    guard (0 < bytes && bytes ≤ intMax)
    let ptr := if reply bytes 1 then Pointer.live bytes none else .null
    return .next { s with pointer := ptr }
  | .ifNullReturn code =>
    match s.pointer with
    | .null => some (.returned code)
    | .live .. => some (.next s)
    | _ => none
  | .storeFirst e => do
    let .live bytes _ := s.pointer | none
    guard (0 < bytes)
    let value ← e.value argc
    return .next { s with pointer := .live bytes (some ⟨value % 256, Nat.mod_lt _ (by decide)⟩) }
  | .loadFirst => do
    guard s.answer.isNone
    let .live bytes (some value) := s.pointer | none
    guard (0 < bytes)
    return .next { s with answer := some value.val }
  | .release =>
    match s.pointer with
    | .live .. => some (.next { s with pointer := .freed })
    | .null => some (.next s)
    | _ => none
  | .returnAnswer => .returned <$> s.answer

structure Observation where
  result : Nat
  steps : Nat
  peakBytes : Nat
  liveAtExit : Nat
  deriving DecidableEq, Repr

/-- One step per decoded instruction. A guard with its immediate return is
one instruction. The cost
of the library allocator and host startup is outside this cost model. -/
def run (argc : Nat) (reply : CAllocatorReply) : List Stmt → State → Option Observation
  | [], _ => none
  | stmt :: rest, s => do
    match ← step argc reply s stmt with
    | .returned value => return ⟨value, 1, s.liveBytes, s.liveBytes⟩
    | .next t =>
      let out ← run argc reply rest t
      return { out with steps := out.steps + 1, peakBytes := max s.liveBytes out.peakBytes }

/-- The certificate is about these exact source bytes and all hosted input
counts on the chosen ABI. Proof checking requires no system C compiler. -/
def Meets (spec : Nat → CAllocatorReply → Observation) (source : String) : Prop :=
  ∃ body, decode source = some body ∧
    ∀ argc ≤ intMax, ∀ reply, run argc reply body {} = some (spec argc reply)

/-- Execution of the actual emitted text first requires successful validation. -/
def observe (source : String) (argc : Nat) (reply : CAllocatorReply) : Option Observation := do
  let body ← decode source
  run argc reply body {}

theorem Meets.observes {spec source} (h : Meets spec source) {n} (hn : n ≤ intMax)
    (reply : CAllocatorReply) : observe source n reply = some (spec n reply) := by
  obtain ⟨body, parsed, correct⟩ := h
  simpa [observe, parsed] using correct n hn reply

end LeanC.C99
