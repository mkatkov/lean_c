# Computational complexity and publication artifacts

LeanC can already express a claim of the form “this resource function grows at most as fast as this representative.” That is a useful component of an algorithm paper. A theory of computational complexity also needs to say **which problem is being solved, by which model, over which inputs and with which quantifiers**. Extending a list of growth rates alone cannot express those statements. The long-term aim is to formalize contributions across the discipline and release executable constructions from a paper as production code at publication time when their target and proofs are available.

## What can extend today

- A resource author supplies `CResource` composition and `HasCost` extraction. The examples include time, peak memory, energy and exact counts. The author must prove the resource laws and show that the extracted function bounds executions. The store and the composition operations alone provide neither result. [Resource interface](../LeanC/Context.lean) · [Resource proofs](../Examples/Resources.lean)
- A new quantitative representative can live in its own module. `QuantLE` compares growth, `StrictQuantBelow` adds reverse non-inclusion, and the linear example proves its position relative to other representatives. The registry constructor `CComplexityGraph.insert` records a class type and its marker instance. It takes no edge proof. `can_insert_quant_memberships_to_list` checks membership of declared neighbours. The sound insertion wrappers additionally require growth proofs for their **explicit** endpoints. An extension registry promising all declared edges should tie every endpoint to its declaration and check every edge. [Open extension](../LeanC/Complexity/Quant.lean) · [Worked linear class](../Examples/ComplexityLinear.lean)
- `ResourceAxis` and the base tag table are closed. New resources can project to existing numeric axes. A genuinely new axis, cost domain or machine model needs a broader interface. `QuantLE` equates degree-zero polynomial growth with constant growth. The closed tag order distinguishes those names. Publish quantitative claims using the growth relation. [Base tags and orders](../LeanC/Complexity/Lattice.lean)
- The local `BigO` uses `max (g n) 1`, so constants can satisfy its zero representative. `costInZero` recovers exact zero separately. `IsFiniteCost` holds for every total `Nat → Nat` function by choosing itself as witness. Proof of termination must quantify over executions. The current `UNDECIDABLE` tag imposes no condition. An undecidability theorem would rule out every decider for a specific problem in a defined model. A total cost can grow with input length even if each individual run finishes. Abstract steps also require a target-specific simulation before they yield a cycle bound. [Big-O definition](../LeanC/Complexity/BigO.lean) · [Value-level membership](../LeanC/Complexity/Bridge.lean)

This Lean example exercises the current interface with a new representative in a separate namespace. The theorem classifies the supplied formula. A paper about an algorithm must additionally derive that formula or an upper bound from its executions.

```lean
import LeanC.CostSpec

namespace PublicationExample
open LeanC

inductive NLogN where | label
def nLogN (n : Nat) := n * Nat.log2 (n + 1)
instance : HasQuantRep .time NLogN where rep := nLogN

example : costInClass (axis := .time) StepCost NLogN ⟨nLogN⟩ :=
  BigO.refl nLogN
end PublicationExample
```

## What the discipline requires

These are proposed extensions. Each row has a different mathematical object or quantifier. Standard examples and topic coverage follow Arora and Barak. [Computational Complexity, table of contents](https://assets.cambridge.org/97805214/24264/toc/9780521424264_toc.pdf)

| Kind of result | Missing representation or obligation | What an executable contribution could supply |
|---|---|---|
| Deterministic time/space, parameterized and amortized analysis | Encoded inputs, size measure (bits, words, graph size), machine/step and storage semantics, worst-case quantification over inputs of that size. Multiple parameters need a domain such as `(n,k)`. Amortized bounds quantify over operation sequences and potentials. | A concrete algorithm, correctness relation and derived bound. For retained heap, track both live bytes at exit and peak along the run. |
| Decision, search, counting and approximation | Languages, promise problems, witness relations, counts or approximation guarantees. Define class membership by existence of a machine meeting its correctness and resource obligations. For NP, quantify over witnesses of polynomial length and a polynomial-time verifier. | A decider, verifier, counting procedure or approximation algorithm according to what the paper constructs. An NP verifier alone takes a proposed witness. |
| Reductions, completeness, hierarchy and lower bounds | Encodings, resource-bounded reductions and preservation of yes/no answers or witnesses. A lower bound quantifies over **all** algorithms in the stated model. Unknown inclusions remain hypotheses or open questions. | A constructive reduction can produce a translator. A separation or lower-bound proof can be published as a theorem without a solver. |
| Randomized, average-case and interactive computation | Distributions or coin traces, adversary/prover strategies, error probabilities, quantifier order, expected versus worst-case costs, and amplification conditions. | An algorithm or protocol participant with an explicit randomness/environment contract and proofs of the promised probabilities. |
| Circuits, parallel, communication, oracle and streaming models | Circuit families with size, depth and uniformity conditions, messages/rounds, oracle costs, number of passes and restricted memory access. A finite advice string per size need not have an effective generator. | A uniform circuit generator, protocol or streaming implementation. Prove the costs of the chosen realization and name external oracles. |
| Quantum, algebraic and proof complexity | Model-specific states, gate sets and approximation/error, field or bit cost, or proof systems and proof length. A classical simulation has its own resource bound. | A circuit description/host controller, arithmetic algorithm or proof checker as applicable, with backend assumptions. |

**Proposed architecture.** Keep growth relations as a library. Above them define problems and encodings, models and execution/acceptance, resource measurements of runs, then class predicates and reductions. For example, `L ∈ P` needs a deterministic machine deciding membership of every encoded input and a polynomial step bound in its length. `P ⊆ NP` needs a theorem transforming the membership evidence for arbitrary `L`. Adding markers named `P` and `NP` supplies neither construction. For a time–space tradeoff, both bounds must quantify over the same machine and runs. Two independent existential membership proofs may use different algorithms. Keep model-specific semantics in separate Lean libraries. Connect executable witnesses to LeanC through a refinement theorem with explicit time/space overhead. This permits growth of the theory without requiring every theorem to target C.

## A paper that ships code

The hosted C99 experiment counts instructions and peak payload in a local Lean interpreter. The Clight milestone uses CompCert transitions and memory permissions. Each published bound must identify its model and the execution to which it applies. [Clight cost model](clight.md) [Checked artifact and cost model](scoped_allocation.md)

A proposed first publication-sized example is a linear scan for the first matching byte in a valid input buffer. The statement specifies the smallest matching index, or absence. Prove functional correctness, absence of invalid reads, at most `n` byte comparisons and constant auxiliary space in a named model. Bind `n` to the live buffer length and target integer representation. Show that the emitted C preserves the result and state which abstract costs survive translation. Empty input, first/last match and absence have observable outcomes. The mathematical theorem can quantify over all finite inputs. An implementation for a fixed ABI must state its representable lengths and available memory, or provide an encoding that lifts that limit. This example exercises scopes, array certificates, loops, result encoding and resources together.

| At publication | Evidence accompanying the paper |
|---|---|
| Formal statement | A versioned Lean theorem corresponding to each principal claim, with domain, encoding, model, resources, assumptions and dependencies. Conditional, existential and nonconstructive results keep those qualifications. |
| Executable witness | An explicit computable implementation with data and control flow in the supported subset. A proof in `Prop` may be erased. A classical existence proof by itself supplies no runnable witness. |
| Translation | The emitted artifact is built from that same witness. A checked refinement theorem relates source inputs, outputs, effects and failure modes to the generated CompCert Clight AST. Include a cost-transfer theorem for each advertised target bound. Distinguish source-to-C assurance from any downstream compiler guarantee. [CompCert semantic preservation](https://compcert.org/man/manual001.html) |
| Production delivery | Pin the sources, proof checker, emitter, compiler/flags, target ABI and runtime contracts. Provide a build entry point and the certified C with its calling and ownership interface. Include instructions for reproducing any tests or benchmarks reported for the installed target. Publish limitations, benchmark conditions and artifact revision with the paper. |
| Theorem-only publication | Publish the checked theorem and definitions. Release any constructive reduction, generator or checker it contains as its own artifact. |

**Acceptance for the research roadmap.** First reproduce the byte-scan proof and generate its certified code from a clean checkout. Next encode a decision problem and verify a polynomial reduction between specified encodings. Then add a result requiring a new model, such as a randomized guarantee, and demonstrate the extra semantic and backend obligations. The prototype currently supplies only pieces of the first milestone.
