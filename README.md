# PoolAllocator-on-Clash

A clocked pool allocator implemented in Haskell using Clash. It manages fixed-size memory blocks using a LIFO free list and synchronous block RAM (BRAM).

## Features

- Compile-time configurable number of blocks and payload type
- Allocation, deallocation, and reading block data
- Pool exhaustion detection and double-free protection
- One-cycle allocation and synchronous RAM reads with one-cycle latency
- Clock, reset, and enable support through a Mealy state machine

## API

```haskell
data AllocatorCmd n a
  = Nop
  | Alloc a
  | Free (Index n)
  | ReadBlockData (Index n)

data AllocatorRes n a
  = Waiting
  | AllocSuccess (Index n)
  | NoFreeBlocks
  | InvalidFree
```

| Command | Description | Response |
| --- | --- | --- |
| `Nop` | No operation. | `Waiting` |
| `Alloc a` | Allocates a block and stores a payload. | `AllocSuccess idx` / `NoFreeBlocks` |
| `Free idx` | Releases a block. | `Waiting` / `InvalidFree` |
| `ReadBlockData idx` | Reads a block from BRAM. | `Waiting` |

The main hardware interface is:

```haskell
poolAllocator
  :: forall dom n a.
     (HiddenClockResetEnable dom, KnownNat n, NFDataX a)
  => Signal dom (AllocatorCmd n a)
  -> (Signal dom (AllocatorRes n a), Signal dom a)
```

Here `n` is the number of blocks, `a` is the payload type, and `dom` is the clock domain. The first output carries command responses, and the second carries RAM data.

## Implementation

`AllocatorState` stores a vector of free block indices and a counter. Only the first `freeCount` entries are active. `initAllocatorState` marks all blocks as free, and `allocatorStep` implements the state transitions. `poolAllocator` connects these transitions to BRAM through `mealy`.

Allocation pops an index from the free list. Deallocation checks the active entries before pushing the released index back. Failed commands leave the allocator state unchanged.

With reset inactive and enable asserted, command responses are available in the current cycle and requested RAM data in the following cycle. Reset restores the free list. Neither reset nor deallocation clears RAM contents. Reads of never-written blocks may be undefined, and the caller must track valid read cycles.

## Build and run

Requirements: GHC 9.6.7 and Cabal.

```bash
git clone https://github.com/AleksAndr1038/PoolAllocator-on-Clash.git
cd PoolAllocator-on-Clash
cabal update
cabal build
cabal test
```

Open the library REPL:

```bash
cabal repl lib:pool-allocator
```

## Example

[`Example.hs`](src/main/Example.hs) provides a clocked `topEntity` demonstrating allocation, reading, and release of graph nodes using a four-block pool.

## Project structure

- [`src/main/PoolAllocator.hs`](src/main/PoolAllocator.hs) — allocator implementation
- [`src/main/Example.hs`](src/main/Example.hs) — hardware usage example
- [`src/test/PoolAllocatorTests.hs`](src/test/PoolAllocatorTests.hs) — allocator tests
- [`pool-allocator.cabal`](pool-allocator.cabal) — package configuration
