# lib/algo.chs - Slice and Sequence Algorithms for chs-col
#
# Provides:
# - Zero-allocation [pure] binary_search_bytes, lower_bound_bytes, upper_bound_bytes, is_sorted_bytes on SLICE.
# - [pure] binary_search_num, lower_bound_num, upper_bound_num, is_sorted_num on LIST<NUMBER>.
# - Introsort (insertion sort <= 16, median-of-three quicksort, heapsort fallback) and dedup_num.

import "./core.chs"

# -----------------------------------------------------------------------------
# 1. Zero-Allocation [pure] Algorithms on Read-Only SLICE
# -----------------------------------------------------------------------------

# Return true if bytes in `s` are in non-decreasing order.
# @pure
# @param  s  SLICE  Byte slice to inspect.
# @return FLAG True if sorted.
task is_sorted_bytes(s: SLICE) -> FLAG:
    n: NUMBER = count of [s]
    if [n] <= 1:
        return true
    mut i: NUMBER = 1
    repeat [n] times:
        if [i] >= [n] -> stop
        prev: NUMBER = call byte_at([s], [i] - 1)
        cur: NUMBER = call byte_at([s], [i])
        if [cur] < [prev]:
            return false
        i += 1
    return true

# Find first index in sorted `s` where `byte >= target` (`lower_bound`).
# @pure
# @param  s       SLICE   Sorted byte slice.
# @param  target  NUMBER  Target byte (0..255).
# @return NUMBER Insertion index in `0..count`.
task lower_bound_bytes(s: SLICE, target: NUMBER) -> NUMBER:
    mut lo: NUMBER = 0
    mut hi: NUMBER = count of [s]
    repeat 64 times:
        if [lo] >= [hi] -> stop
        diff: NUMBER = [hi] - [lo]
        half: NUMBER = ([diff] - ([diff] % 2)) / 2
        mid: NUMBER = [lo] + [half]
        v: NUMBER = call byte_at([s], [mid])
        if [v] < [target]:
            lo = [mid] + 1
        else:
            hi = [mid]
    return [lo]

# Find first index in sorted `s` where `byte > target` (`upper_bound`).
# @pure
# @param  s       SLICE   Sorted byte slice.
# @param  target  NUMBER  Target byte (0..255).
# @return NUMBER Upper-bound index in `0..count`.
task upper_bound_bytes(s: SLICE, target: NUMBER) -> NUMBER:
    mut lo: NUMBER = 0
    mut hi: NUMBER = count of [s]
    repeat 64 times:
        if [lo] >= [hi] -> stop
        diff: NUMBER = [hi] - [lo]
        half: NUMBER = ([diff] - ([diff] % 2)) / 2
        mid: NUMBER = [lo] + [half]
        v: NUMBER = call byte_at([s], [mid])
        if [v] <= [target]:
            lo = [mid] + 1
        else:
            hi = [mid]
    return [lo]

# Binary-search sorted `s` for `target`, returning `Ok(idx)` or `Err(insert_idx)`.
# @pure
# @param  s       SLICE   Sorted byte slice.
# @param  target  NUMBER  Target byte (0..255).
# @return Result<NUMBER, NUMBER> Found index or insertion index.
#[allow(W014)]
task binary_search_bytes(s: SLICE, target: NUMBER) -> Result<NUMBER, NUMBER>:
    idx: NUMBER = call lower_bound_bytes([s], [target])
    n: NUMBER = count of [s]
    if [idx] < [n]:
        v: NUMBER = call byte_at([s], [idx])
        if [v] == [target]:
            return Ok([idx])
    return Err([idx])

# -----------------------------------------------------------------------------
# 2. [pure] Search & Inspection on LIST<NUMBER>
# -----------------------------------------------------------------------------

# Return true if `xs` is sorted in non-decreasing order.
# @pure
# @param  xs  LIST<NUMBER>  List to check.
# @return FLAG True if sorted.
task is_sorted_num(xs: LIST<NUMBER>) -> FLAG:
    n: NUMBER = count of [xs]
    if [n] <= 1:
        return true
    mut i: NUMBER = 1
    repeat [n] times:
        if [i] >= [n] -> stop
        get [xs][i - 1] or 0 -> [prev]
        get [xs][i] or 0 -> [cur]
        if [cur] < [prev]:
            return false
        i += 1
    return true

# Find first index in sorted `xs` where `xs[i] >= target`.
# @pure
# @param  xs      LIST<NUMBER>  Sorted list.
# @param  target  NUMBER        Target value.
# @return NUMBER Lower-bound index.
task lower_bound_num(xs: LIST<NUMBER>, target: NUMBER) -> NUMBER:
    mut lo: NUMBER = 0
    mut hi: NUMBER = count of [xs]
    repeat 64 times:
        if [lo] >= [hi] -> stop
        diff: NUMBER = [hi] - [lo]
        half: NUMBER = ([diff] - ([diff] % 2)) / 2
        mid: NUMBER = [lo] + [half]
        get [xs][mid] or 0 -> [v]
        if [v] < [target]:
            lo = [mid] + 1
        else:
            hi = [mid]
    return [lo]

# Find first index in sorted `xs` where `xs[i] > target`.
# @pure
# @param  xs      LIST<NUMBER>  Sorted list.
# @param  target  NUMBER        Target value.
# @return NUMBER Upper-bound index.
task upper_bound_num(xs: LIST<NUMBER>, target: NUMBER) -> NUMBER:
    mut lo: NUMBER = 0
    mut hi: NUMBER = count of [xs]
    repeat 64 times:
        if [lo] >= [hi] -> stop
        diff: NUMBER = [hi] - [lo]
        half: NUMBER = ([diff] - ([diff] % 2)) / 2
        mid: NUMBER = [lo] + [half]
        get [xs][mid] or 0 -> [v]
        if [v] <= [target]:
            lo = [mid] + 1
        else:
            hi = [mid]
    return [lo]

# Binary-search sorted `xs` for `target`, returning `Ok(idx)` or `Err(insert_idx)`.
# @pure
# @param  xs      LIST<NUMBER>  Sorted list.
# @param  target  NUMBER        Target value.
# @return Result<NUMBER, NUMBER> Found index or insertion index.
#[allow(W014)]
task binary_search_num(xs: LIST<NUMBER>, target: NUMBER) -> Result<NUMBER, NUMBER>:
    idx: NUMBER = call lower_bound_num([xs], [target])
    n: NUMBER = count of [xs]
    if [idx] < [n]:
        get [xs][idx] or 0 -> [v]
        if [v] == [target]:
            return Ok([idx])
    return Err([idx])

# -----------------------------------------------------------------------------
# 3. Introsort (Insertion Sort <= 16, Median-of-Three Quicksort, Heapsort Fallback) & Dedup
# -----------------------------------------------------------------------------

# Swap elements `i` and `j` in `xs`.
# @pure
# @param  xs  LIST<NUMBER>  List.
# @param  i   NUMBER        First index.
# @param  j   NUMBER        Second index.
# @return LIST<NUMBER> List with `i` and `j` swapped.
#[allow(W014)]
task swap_pick(xs: LIST<NUMBER>, k: NUMBER, i: NUMBER, j: NUMBER, vi: NUMBER, vj: NUMBER) -> NUMBER:
    if [k] == [i]:
        return [vj]
    if [k] == [j]:
        return [vi]
    get [xs][k] or 0 -> [cur]
    return [cur]

#[allow(W014)]
task list_swap_num(xs: LIST<NUMBER>, i: NUMBER, j: NUMBER) -> LIST<NUMBER>:
    if [i] == [j]:
        return [xs]
    n: NUMBER = count of [xs]
    get [xs][i] or 0 -> [vi]
    get [xs][j] or 0 -> [vj]
    mut out: LIST<NUMBER> = []
    mut k: NUMBER = 0
    repeat [n] times:
        add call swap_pick([xs], [k], [i], [j], [vi], [vj]) to [out]
        k += 1
    return [out]

# Return `floor(2 * log2(n))` for Introsort depth limit.
# @pure
# @param  n  NUMBER  Element count.
# @return NUMBER Maximum recursion depth.
task introsort_depth_limit(n: NUMBER) -> NUMBER:
    mut x: NUMBER = [n]
    mut lg: NUMBER = 0
    repeat 64 times:
        if [x] <= 1 -> stop
        x = ([x] - ([x] % 2)) / 2
        lg += 1
    return [lg] * 2

# Insertion sort on subrange `[lo, hi]` (inclusive).
# @pure
# @param  xs  LIST<NUMBER>  List.
# @param  lo  NUMBER        Start index.
# @param  hi  NUMBER        End index (inclusive).
# @return LIST<NUMBER> Sorted subrange.
task insertion_sort_range(xs: LIST<NUMBER>, lo: NUMBER, hi: NUMBER) -> LIST<NUMBER>:
    mut cur: LIST<NUMBER> = [xs]
    mut i: NUMBER = [lo] + 1
    span: NUMBER = [hi] - [lo] + 1
    repeat [span] times:
        if [i] > [hi] -> stop
        mut j: NUMBER = [i]
        repeat [i] - [lo] times:
            if [j] <= [lo] -> stop
            get [cur][j - 1] or 0 -> [a]
            get [cur][j] or 0 -> [b]
            if [a] <= [b] -> stop
            cur = call list_swap_num([cur], [j] - 1, [j])
            j = [j] - 1
        i += 1
    return [cur]

# Return larger child index inside `[lo, hi]` for heapsort fallback.
# @pure
# @param  xs    LIST<NUMBER>  List.
# @param  lo    NUMBER        Subrange base.
# @param  root  NUMBER        Relative root index.
# @param  len   NUMBER        Subrange length.
# @return NUMBER Best child relative index.
task hsort_best_child(xs: LIST<NUMBER>, lo: NUMBER, root: NUMBER, len: NUMBER) -> NUMBER:
    left: NUMBER = [root] * 2 + 1
    right: NUMBER = [left] + 1
    if [right] >= [len]:
        return [left]
    get [xs][lo + [left]] or 0 -> [lv]
    get [xs][lo + [right]] or 0 -> [rv]
    if [rv] > [lv]:
        return [right]
    return [left]

# Sift down relative index `start` within subrange `[lo, lo + len)`.
# @pure
# @param  xs     LIST<NUMBER>  List.
# @param  lo     NUMBER        Subrange base.
# @param  start  NUMBER        Relative root index.
# @param  len    NUMBER        Subrange length.
# @return LIST<NUMBER> Updated list.
task hsort_sift_down(xs: LIST<NUMBER>, lo: NUMBER, start: NUMBER, len: NUMBER) -> LIST<NUMBER>:
    mut cur: LIST<NUMBER> = [xs]
    mut root: NUMBER = [start]
    repeat [len] times:
        if [root] * 2 + 1 >= [len] -> stop
        best: NUMBER = call hsort_best_child([cur], [lo], [root], [len])
        get [cur][lo + [root]] or 0 -> [rv]
        get [cur][lo + [best]] or 0 -> [bv]
        if [rv] >= [bv] -> stop
        cur = call list_swap_num([cur], [lo] + [root], [lo] + [best])
        root = [best]
    return [cur]

# Heapsort fallback on subrange `[lo, hi]` (O(n log n) worst-case).
# @pure
# @param  xs  LIST<NUMBER>  List.
# @param  lo  NUMBER        Start index.
# @param  hi  NUMBER        End index (inclusive).
# @return LIST<NUMBER> Sorted subrange.
task heapsort_range(xs: LIST<NUMBER>, lo: NUMBER, hi: NUMBER) -> LIST<NUMBER>:
    len: NUMBER = [hi] - [lo] + 1
    if [len] <= 1:
        return [xs]
    mut cur: LIST<NUMBER> = [xs]
    half: NUMBER = ([len] - ([len] % 2)) / 2
    mut start: NUMBER = [half] - 1
    repeat [half] times:
        if [start] < 0 -> stop
        cur = call hsort_sift_down([cur], [lo], [start], [len])
        start = [start] - 1
    mut end: NUMBER = [len] - 1
    repeat [len] times:
        if [end] <= 0 -> stop
        cur = call list_swap_num([cur], [lo], [lo] + [end])
        cur = call hsort_sift_down([cur], [lo], 0, [end])
        end = [end] - 1
    return [cur]

# Choose median-of-three pivot value for `[lo, hi]` and place pivot at `hi`.
# @pure
# @param  xs  LIST<NUMBER>  List.
# @param  lo  NUMBER        Start index.
# @param  hi  NUMBER        End index.
# @return LIST<NUMBER> List with median pivot moved to `hi`.
task median3_pivot(xs: LIST<NUMBER>, lo: NUMBER, hi: NUMBER) -> LIST<NUMBER>:
    diff: NUMBER = [hi] - [lo]
    half: NUMBER = ([diff] - ([diff] % 2)) / 2
    mid: NUMBER = [lo] + [half]
    mut cur: LIST<NUMBER> = [xs]
    get [cur][lo] or 0 -> [a]
    get [cur][mid] or 0 -> [b]
    if [b] < [a]:
        cur = call list_swap_num([cur], [lo], [mid])
    get [cur][lo] or 0 -> [a2]
    get [cur][hi] or 0 -> [c2]
    if [c2] < [a2]:
        cur = call list_swap_num([cur], [lo], [hi])
    get [cur][mid] or 0 -> [b3]
    get [cur][hi] or 0 -> [c3]
    if [b3] < [c3]:
        cur = call list_swap_num([cur], [mid], [hi])
    return [cur]

# Recursive Introsort over `[lo, hi]` with depth limit `depth_left`.
# @pure
# @param  xs          LIST<NUMBER>  List.
# @param  lo          NUMBER        Start index.
# @param  hi          NUMBER        End index (inclusive).
# @param  depth_left  NUMBER        Remaining quicksort depth before heapsort fallback.
# @return LIST<NUMBER> Sorted list.
task introsort_range(xs: LIST<NUMBER>, lo: NUMBER, hi: NUMBER, depth_left: NUMBER) -> LIST<NUMBER>:
    len: NUMBER = [hi] - [lo] + 1
    if [len] <= 1:
        return [xs]
    if [len] <= 16:
        return call insertion_sort_range([xs], [lo], [hi])
    if [depth_left] <= 0:
        return call heapsort_range([xs], [lo], [hi])
    mut cur: LIST<NUMBER> = call median3_pivot([xs], [lo], [hi])
    get [cur][hi] or 0 -> [pivot]
    mut store: NUMBER = [lo]
    mut j: NUMBER = [lo]
    repeat [hi] - [lo] times:
        get [cur][j] or 0 -> [vj]
        if [vj] < [pivot]:
            cur = call list_swap_num([cur], [store], [j])
            store += 1
        j += 1
    cur = call list_swap_num([cur], [store], [hi])
    cur = call introsort_range([cur], [lo], [store] - 1, [depth_left] - 1)
    return call introsort_range([cur], [store] + 1, [hi], [depth_left] - 1)

# Sort `xs` in non-decreasing order using Introsort (O(n log n) worst-case).
# @pure
# @param  xs  LIST<NUMBER>  Input list.
# @return LIST<NUMBER> Sorted list.
task sort_unstable_num(xs: LIST<NUMBER>) -> LIST<NUMBER>:
    n: NUMBER = count of [xs]
    if [n] <= 1:
        return [xs]
    limit: NUMBER = call introsort_depth_limit([n])
    return call introsort_range([xs], 0, [n] - 1, [limit])

# Remove consecutive duplicate elements from `xs`.
# @pure
# @param  xs  LIST<NUMBER>  Input list (typically sorted).
# @return LIST<NUMBER> Deduplicated list.
#[allow(W014)]
task dedup_num(xs: LIST<NUMBER>) -> LIST<NUMBER>:
    n: NUMBER = count of [xs]
    if [n] <= 1:
        return [xs]
    get [xs][0] or 0 -> [first]
    mut out: LIST<NUMBER> = [[first]]
    mut prev: NUMBER = [first]
    mut i: NUMBER = 1
    repeat [n] - 1 times:
        get [xs][i] or 0 -> [cur]
        if [cur] != [prev]:
            add [cur] to [out]
            prev = [cur]
        i += 1
    return [out]
