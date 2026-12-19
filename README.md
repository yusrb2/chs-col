# chs-col

Zero-bloat, stack-first, and arena-first collection primitives for `chant-lang`.

## Design Principles

- **Zero-bloat & low magic:** No GC, no `malloc`, no `stdio`, no hidden vtables.
- **Stack-first & Arena-first:** Fixed-capacity primitives (`BitSet64`, `BitSet`, `RingBuf`, `FixedHashMap`) operate without dynamic arena growth; dynamic collections (`ArenaVec`, `SmallVec`, `HashMap`, `HashSet`, `BinaryHeap`) take `arena_id` as their first parameter on allocating operations.
- **Pure-by-default:** All hashing, comparison, inspection, and lookup functions are marked `[pure]`.
- **Static Contracts:** Provides `Hash`, `Eq`, and `Ord` contracts with `ColErr` and `Ordering` enums.

## Modules

- `lib/core.chs` — `ColErr`, `Ordering`, `Hash`/`Eq`/`Ord` contracts, and 8-byte unrolled `[pure]` `hash_bytes`.
- `lib/stack.chs` — `BitSet64`, `BitSet`, `RingBuf`, `FixedHashMap`.
- `lib/arena.chs` — `ArenaVec`, `SmallVec`, `HashMap`, `HashSet`, `BinaryHeap` (plus min-heap helpers).
- `lib/col.chs` — Public entry point, inline tests, and micro-benchmarks.

## Verification

```sh
chant fmt --check lib/core.chs lib/stack.chs lib/arena.chs lib/col.chs
chant check --strict lib/col.chs
chant test lib/col.chs
chant test --sanitize lib/col.chs
chant bench lib/col.chs
chant build --release lib/col.chs -o /tmp/chs_col_rel
```
