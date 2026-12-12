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

## Migration and backend obligations

Code that formerly constructed `CDynamicMemoryBlock.mk` from an unsigned type, used `CVarIndex.value`, or treated `CFixedSizeMemoryBlock` as allocated should use `CHeap.allocate` and the success handle. A known count is a constant request. An unknown count comes from evaluation. The separate dynamic `CArrayType` constructors and coercions to raw pointers were removed. For `CExpr.index` on a static block, pass `Fin n` directly.

The [Clight program](clight.md) uses the evaluated count with CompCert malloc, then proves the byte store, load, and loss of access on free. An explicit admission input models refusal before CompCert malloc. The earlier hosted experiment connects its local interpreter to its emitted text. The general heap records live allocation metadata. A backend still has to validate the ABI layouts, check the multiplication before performing it in `size_t`, branch on the actual allocator response, and implement addresses, contents, access permissions and initialization. A positive-size resize must preserve the required byte prefix on success. Keeping the old block live on a zero request requires an explicit branch before a native allocator call. Deriving peak live bytes, stack use and allocator overhead belongs to the resource model. [Roadmap](roadmap.md) · [C99 allocator contract, §7.20.3](https://www.open-std.org/jtc1/sc22/wg14/www/docs/n1256.pdf)
