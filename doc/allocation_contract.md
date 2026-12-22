# Dynamic allocation of computed element types and counts

`CHeap.allocate` implements the allocation metadata contract in Lean. Both a fresh allocation and a resize take an evaluated element description and a signed count. The target supplies the supported layouts and `sizeMax`. A client must inspect the result or prove success before obtaining a live block. Static arrays keep their original type-level extents. [Allocation implementation](../LeanC/Allocation.lean) · [Static arrays](../LeanC/Arrays.lean)

## Construction and lifetime

| Request or transition | Model behavior |
|---|---|
| Negative count, unsupported layout or oversized product | Return a distinct rejection and the input heap. Arithmetic on the count and stride uses Lean integers/naturals before comparison with the target limit. |
| Zero count | Return `empty` and the input heap, for both allocation and resize. An existing block survives a zero-size resize. Use `free` to release it explicitly. |
| Valid positive request | Consult the supplied allocator reply with exactly `count × object size` bytes and the required alignment. A declined request preserves the input heap. |
| Granted allocation | Install the request at a fresh generation. `block?` provides a `CDynamicMemoryBlock` whose ID resolves to that exact request in the new heap. |
| Granted resize | Remove the old generation and install a fresh one. Aliases of the old generation cannot satisfy its lookup in the resulting heap. `preserves_other` transports unrelated live blocks through the transition. |
| Index and release | `atIndex?` takes a live handle and signed index. It shares `boundedIndex?` with [computed static indexing](clight.md#computed-indexing). Success gives a `Fin` bounded by the evaluated count. `element_range` proves its last byte is within the requested extent and its offset respects alignment. `free` requires a live handle in the current heap. |

A heap is an immutable model state. The caller threads the resulting heap through one execution. Theorems about earlier states keep their original meaning. `fresh_generation`, `resize_retires_old` and `free_dead` state the corresponding lifetime guarantees. [Transition proofs](../LeanC/Allocation.lean)

## Using a computed type

`CEvaluatedAllocation` accepts any expression evaluation relation. Its witness supplies the request and the heap left by evaluation. Its `allocate` method starts at that heap. For signed 32-bit arithmetic, `evaluatedI32RequestIn` accepts scoped selector and count expressions, a mapping from the selector to an element description, and proofs of their values in the same initialized environment. `evaluatedI32Request` retains the closed-expression API. The [hosted program](scoped_allocation.md) proves its allocation extent for every input count. [Expression bridge](../LeanC/Verification.lean)

This example checks the public allocation entry point. A complete expression-to-allocation example is in the [allocation tests](../Tests/TestAllocation.lean).

```lean
import LeanC.Memory
open LeanC

private def byteTarget : CAllocationTarget Unit where
  sizeMax := 255
  layout _ := some ⟨1, 1, by decide, by decide, by decide⟩

example : ((CHeap.empty byteTarget).allocate .fresh ⟨(), 7⟩
    (fun bytes alignment => bytes == 7 && alignment == 1)).1.lookup 0 =
    some ⟨(), 7⟩ := rfl
```

## Resource proofs before lowering

The [source constructors](../LeanC/AllocationConstruction.lean) reuse the typed counts, `CEvaluatedAllocation`, and live handles. A guard must evaluate for every admitted input and agree with the allocator's decision, including invalid counts, size overflow and refusal. The element types in these constructors are fixed scalar declarations. Resize may change the declaration. The more general computed-type interface above still needs a corresponding lowering theorem.

[Heap accounting](../LeanC/HeapAccounting.lean) sums the sizes of live generations. Let `L` be the initial live cells, `m` the old count, and `n` the new count on a grant. For these pure operands the following bounds include the lifetime of the objects.

| Operation | Peak live cells | Live cells on return |
|---|---|---|
| Refused allocation or resize | L | L |
| Granted allocation | L + n | L + n |
| Granted resize | L + n | L + n − m |
| Release | L | L − m |

The [source model](../LeanC/AllocationUsage.lean) charges the guard and decision on either path. Success also pays for the count operands, conversion, scaling and reserve. Resize includes length selection, a read and write per copied byte and release. Reserve and release each cost one abstract operation. A claim about allocator internals requires a separate model.

The [source example](../Examples/SourceAllocation.lean) uses requested cells as its size measure. With the identity capacity, Lean proves constant work for fresh allocation, a linear work bound for resize, and a linear bound on additional storage for both. It rejects that *capacity function* under a constant storage requirement. A proof that every grant fits 32 cells permits constant capacity, even with large refused requests. These are upper bounds. The rejection theorem concerns the chosen function on natural sizes and makes no lower-bound claim about a finite-width machine.

[Delivery](../LeanC/Native/AllocationConstruction.lean) returns one Clight statement with its proof for every matching initial state. The library installs the allocator symbols, realizes every valid heap and supplies the input temporaries. It also proves that every admitted old size has a possible live handle. [Allocation](../Examples/NativeAdmission.lean) and [resize](../Examples/NativeResize.lean) use the same code with and without an additional event limit. [The heap program](../Examples/NativeHeap.lean) uses the delivered release. These are statement proofs. The universal expression export and the C printer remain separate obligations.

**Additional source limits.** [Preparation](../LeanC/AllocationConstruction.lean) checks both standard costs and `ctx.requiresResources` on the [full operation](../LeanC/AllocationUsage.lean). On refusal, the guard and decision are still charged. On a grant, allocation includes the count and reservation. Resize includes both counts, the original pointer, reservation, prefix copy and release. Standalone release charges the pointer and release. Each earlier limit remains in force when another model is added.

Resource authors implementing [`SourceCharges`](../LeanC/Context.lean#L137) must supply `reserve`, `copyPrefix` and `release`. The first two prices cover all amounts up to the element and byte capacities respectively. The release price covers any valid extent of the element type. A model can assign zero explicitly to an operation that has no effect on that resource. The path theorems assume the primitive costs are covered by those prices. Proving an actual measurement fits a primitive price remains a model-specific obligation.

[The read log experiment](../Tests/TestStorageComposition.lean) retains one log cell per variable read. The example needs caps of 3 for fresh allocation, 4 for resize and 1 for release. A second log charges per reserved element, copied byte and release. For the U16 resize with identity capacity its uniform allowance must cover `n + 2*n + 1` at every size. The actual common prefix may be shorter. Zero read allowance rules out all three constructions. [Sufficient limits](../Tests/TestAllocationLimits.lean) preserve their exact Clight statements.

[The shared contract proof](../LeanC/Contract/Allocation.lean) derives `CContext.Satisfies` from the prepared fresh, resize and release operations. It records logical requests and the installed and retired generations. On refusal the metadata stays unchanged. The frame covers every untouched generation. The reservation cap is equivalent to bounding granted cells per admitted input. [A one-cell to one-cell resize](../Tests/TestAllocationContract.lean) witnesses zero net growth with a one-cell grant. Peak storage here counts additional source cells above entry storage. The [Clight contract](../LeanC/Native/Contract/Allocation.lean) relates those observations to the delivered statements under the original memory, input and linking assumptions.

On a grant the recorded `malloc` return realizes the old heap and the new region simultaneously. The peak additional accessible storage across Clight states is exactly the requested payload in bytes plus the model's eight-byte header. A guard refusal leaves every recorded memory unchanged, so the peak increase is zero. This refusal occurs before calling the allocator. The result concerns the selected Clight memory model. Physical allocator overhead is outside its scope.

The [standalone release proof](../LeanC/Native/Contract/Allocation.lean) identifies the block passed to `free` and the loss of permissions at its return. The [resize proof](../LeanC/Native/Contract/Resize.lean) follows a grant on that same delivered statement through allocation, copying and release. For a common prefix of n bytes the loop executes one-byte `EF_memcpy` operations at offsets n − 1 down to zero. Each operation uses the corresponding old and new addresses and produces the recorded successor memory. Both regions remain live until the old block is passed to `free`. At its return the old block has lost its permissions and the new region remains live. These observations concern a single prepared scalar resize in the current target model.

[Fresh allocation and release tests](../Tests/TestAllocationPreservation.lean) use the prepared operations. In the [equal-size resize test](../Tests/TestResizeHistory.lean), one U16 holding `0x1234` survives both outcomes. A grant copies offsets 1 and 0 and needs ten additional accessible bytes at peak. Guard refusal requires zero. The live cell count at exit equals the entry count either way.

### Peak across two operations

[The sequence proof](../Tests/TestAllocationSequenceHistory.lean) starts with a first operation of peak `p` that retains one fresh region of `n` payload bytes and the eight-byte header. Assume these bytes account for all additional live storage at the boundary. If that region remains live when the second operation grants storage of peak `q` bytes including its header, the exact combined peak is `max p (n + 8 + q)`. The allocation return witnesses both disjoint regions on one Clight path.

For two accepted requests of `k` U16 elements, the same prepared statement executes twice within 14 Clight transitions. It leaves `2k` source cells live and requires exactly `4k + 16` additional accessible bytes. At `k = 1` each statement fits ten bytes relative to its own entry. The pair needs twenty. Reusing the result temporary does not release the first allocation. This experiment covers one retained region and a second grant.

### Tracking live addresses through release

[The lifetime proof](../LeanC/Native/Contract/Lifetime.lean) keeps a duplicate-free list of exactly the addresses accessible now that were inaccessible at entry. `Account.exit` gives the exact retained count. A separate peak records the largest such count along the history. `Account.budget_iff` characterizes the standard budget by the transition count, peak and retention together. [The release and reuse test](../Tests/TestAllocationLifetimeHistory.lean) applies it to a second grant after a free.

- A fresh grant appends its disjoint payload and eight header bytes. With the region, frame and local peak evidence, the new peak is the maximum of the old peak and the new live count.
- A release removes the addresses of the freed block and preserves the earlier peak. Freeing a block already live at entry removes no bytes from the list of additional addresses.

The rules iterate over finite histories under their stated memory and step premises. In the checked U16 example the first allocation's actual result temporary supplies the release pointer. A second allocation receives a different block. For every accepted count `k`, the live source cell counts are `k`, zero and `k` at the three boundaries. The peak is exactly `2k + 8` additional accessible bytes within 19 Clight transitions. Keeping both allocations live requires `4k + 16`. The proof covers the prepared statements. General source sequence construction remains open.

**Resize with other live blocks.** For prior peak `P`, currently retained additional bytes `B` and new payload size `N`, `Account.resize` proves the exact peak `max P (B + N + 8)`. The grant witnesses simultaneous accessibility before the old block is released. At exit the account removes only that block and includes the new region. `Tracked` requires each additional byte to belong to a live source generation. This lets the heap relation establish simultaneous accessibility even for unrelated retained allocations. Empty, grant, release and successful resize preserve that condition. `Account.refusal` leaves the peak and retained addresses unchanged on guard refusal.

## Migration and backend obligations

Code that formerly constructed `CDynamicMemoryBlock.mk` from an unsigned type, used `CVarIndex.value`, or treated `CFixedSizeMemoryBlock` as allocated should use `CHeap.allocate` and the success handle. A known count is a constant request. An unknown count comes from evaluation. The separate dynamic `CArrayType` constructors and coercions to raw pointers were removed. For `CExpr.index` on a static block, pass `Fin n` directly.

For a raw pointer expression `p`, use `CExpr.deref p`. The operand type fixes its pointee. The old equality and type-wide `CArray.isAllocated` argument are gone. A raw syntax node alone has no safety guarantee. [Certified reads and stores](clight.md#dynamic-storage-and-pointer-access) check the individual pointer at the time of access.

## CompCert memory and execution

The x86-64 [heap relation](../LeanC/Native/HeapRelation.lean) reuses the existing request, result, handle and generation lookup. Its generic payload theorem assumes the target size limit fits U64. [The scalar target](../LeanC/Native/HeapScalar.lean) proves each selected stride and alignment against CompCert's actual type and memory chunk. It supports fixed-width integers, character bytes and binary32/binary64. Client-defined layouts still require a corresponding representation theorem before typed access.

- [Allocation and release](../LeanC/Native/HeapCalls.lean) use real Clight calls. The signed count and product are proved in range on the granted path. CompCert malloc always grants its allocation. A decline in the source model means the operation must be skipped. `Realizes.no_block` preserves the relation in that case.
- [Conditional allocation](../LeanC/Native/AllocationBranch.lean) proves a guard and the source outcome agree before taking the call or skipping it. [The U16 example](../Examples/NativeAdmission.lean) proves agreement for every signed 64-bit count and 32-bit reply, with zero additional bytes and unchanged temporaries on rejection. A nonpositive count skips the reply. [Execution bounds](clight.md#conditional-allocation)
- [Guarded resize](../LeanC/Native/ResizeBranch.lean) reuses the allocation decision and checked count expressions. A refusal or zero count preserves the old block, contents and temporaries. On a grant the [Clight statement](../LeanC/Native/ResizeStatement.lean) allocates, copies the first `min(oldBytes, newBytes)` bytes and frees the original. All old aliases lose permission. Other blocks retain their contents and permissions. [Typed readback](../LeanC/Native/ResizeMemory.lean) preserves initialized scalar elements of the same kind that fit in the shared prefix. Reinterpreting copied bytes as a different kind needs separate evidence. Elements wholly beyond the prefix are uninitialized. [Proof and target budget](clight.md#guarded-resize)
- [Computed heap pointers](../LeanC/Native/ComputedPointer.lean) use the live generation and its exact element count. Each signed displacement must keep the pointer inside the array or one past it. Only an interior position can supply a read or write. [The offset example](../Examples/NativeOffset.lean) proves two different computations identify the same element.
- [The closed example](../Examples/NativeHeapMain.lean) covers all positive signed 64-bit counts as literal inputs to a shared statement sequence. It includes the allocator header in peak memory and proves release leaves zero additional bytes accessible. The [historical Rocq program](rocq_lessons.md#the-combined-claim-to-recover-in-lean) handled an explicit admission input and volatile reads. A separate [native program](clight.md#volatile-scalar-globals) verifies volatile inputs and conditional output. Its input rule still needs to be combined with admission and the allocation lifecycle.

Remaining work includes computing layout and overflow rejection guards for additional targets, selecting the layout from a computed type in the actual target program, supporting further pointer operations and layouts and modeling any host allocation limits. [Roadmap](roadmap.md)
