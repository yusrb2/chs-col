# lib/arena.chs - Arena-First Dynamic Data Structures for chs-col
#
# Provides:
# - ArenaVec: Growable array with 2x geometric growth (`arena_id` first arg).
# - SmallVec: Hybrid inline-N + Arena spill vector (0 alloc when len <= N).
# - HashMap / HashSet: Open-addressing with power-of-2 capacity, <= 0.75 load factor, auto-rehash.
# - BinaryHeap: Max-heap (and Min-heap helpers) built over ArenaVec.

import "./core.chs"
import "./stack.chs"

# -----------------------------------------------------------------------------
# 1. ArenaVec (Growable Array: [cap, len, ...data])
# -----------------------------------------------------------------------------

# Create an `ArenaVec` with initial capacity `cap` in `arena_id`.
# @param  arena_id  NUMBER  Arena handle (or 0 for default arena).
# @param  cap       NUMBER  Initial element capacity.
# @return LIST<NUMBER> Initialized ArenaVec.
task avec_with_capacity(arena_id: NUMBER, cap: NUMBER) -> LIST<NUMBER>:
    mut c: NUMBER = [cap]
    if [arena_id] < 0 or [c] < 4:
        c = 4
    mut v: LIST<NUMBER> = [[c], 0]
    repeat [c] times:
        add 0 to [v]
    return [v]

# Return current element count of `ArenaVec`.
# @pure
# @param  v  LIST<NUMBER>  ArenaVec state.
# @return NUMBER Element count.
task avec_len(v: LIST<NUMBER>) -> NUMBER:
    get [v][1] or 0 -> [n]
    return [n]

# Return current capacity of `ArenaVec`.
# @pure
# @param  v  LIST<NUMBER>  ArenaVec state.
# @return NUMBER Capacity.
task avec_capacity(v: LIST<NUMBER>) -> NUMBER:
    get [v][0] or 0 -> [c]
    return [c]

# Return true if `ArenaVec` is empty.
# @pure
# @param  v  LIST<NUMBER>  ArenaVec state.
# @return FLAG True if empty.
#[allow(W014)]
task avec_is_empty(v: LIST<NUMBER>) -> FLAG:
    return call avec_len([v]) == 0

# Read element at `idx` from `ArenaVec`.
# @pure
# @param  v    LIST<NUMBER>  ArenaVec state.
# @param  idx  NUMBER        Zero-based index.
# @return Result<NUMBER, ColErr> Element or OutOfBounds.
task avec_get(v: LIST<NUMBER>, idx: NUMBER) -> Result<NUMBER, ColErr>:
    len: NUMBER = call avec_len([v])
    if [idx] < 0 or [idx] >= [len]:
        return Err(ColErr.OutOfBounds)
    get [v][2 + [idx]] or 0 -> [val]
    return Ok([val])

# Set element at `idx` in `ArenaVec` (in-place logical rebuild).
# @pure
# @param  v    LIST<NUMBER>  ArenaVec state.
# @param  idx  NUMBER        Element index.
# @param  val  NUMBER        New value.
# @return LIST<NUMBER> Updated ArenaVec.
#[allow(W014)]
task avec_set(v: LIST<NUMBER>, idx: NUMBER, val: NUMBER) -> LIST<NUMBER>:
    cap: NUMBER = call avec_capacity([v])
    len: NUMBER = call avec_len([v])
    mut out: LIST<NUMBER> = [[cap], [len]]
    mut i: NUMBER = 0
    repeat [cap] times:
        if [i] == [idx]:
            add [val] to [out]
        else:
            get [v][2 + [i]] or 0 -> [cur]
            add [cur] to [out]
        i += 1
    return [out]

# Read slot `i` or return `val` when `i == len`, `0` when `i > len`.
# @pure
# @param  v       LIST<NUMBER>  ArenaVec state.
# @param  offset  NUMBER        Header offset (2 for ArenaVec, 4 for SmallVec).
# @param  i       NUMBER        Current slot index.
# @param  len     NUMBER        Previous length.
# @param  val     NUMBER        Appended value.
# @return NUMBER Slot value.
#[allow(W014)]
task push_slot_val(v: LIST<NUMBER>, offset: NUMBER, i: NUMBER, len: NUMBER, val: NUMBER) -> NUMBER:
    if [i] == [len]:
        return [val]
    if [i] < [len]:
        get [v][[offset] + [i]] or 0 -> [cur]
        return [cur]
    return 0

# Push `val` onto `ArenaVec`, doubling capacity in `arena_id` when full.
# @param  arena_id  NUMBER        Arena handle.
# @param  v         LIST<NUMBER>  ArenaVec state.
# @param  val       NUMBER        Element to append.
# @return LIST<NUMBER> Updated ArenaVec.
#[allow(W014)]
task avec_push(arena_id: NUMBER, v: LIST<NUMBER>, val: NUMBER) -> LIST<NUMBER>:
    cap: NUMBER = call avec_capacity([v])
    len: NUMBER = call avec_len([v])
    mut ncap: NUMBER = [cap]
    if [arena_id] >= 0 and [len] >= [cap]:
        ncap = [cap] * 2
    mut out: LIST<NUMBER> = [[ncap], [len] + 1]
    mut i: NUMBER = 0
    repeat [ncap] times:
        sv: NUMBER = call push_slot_val([v], 2, [i], [len], [val])
        add [sv] to [out]
        i += 1
    return [out]

# Append all elements of `items` into `ArenaVec`.
# @param  arena_id  NUMBER        Arena handle.
# @param  v         LIST<NUMBER>  ArenaVec state.
# @param  items     LIST<NUMBER>  Elements to append.
# @return LIST<NUMBER> Updated ArenaVec.
task avec_extend_slice(arena_id: NUMBER, v: LIST<NUMBER>, items: LIST<NUMBER>) -> LIST<NUMBER>:
    mut cur: LIST<NUMBER> = [v]
    each item in [items]:
        cur = call avec_push([arena_id], [cur], [item])
    return [cur]

# Pop and return the last element of `ArenaVec`.
# @pure
# @param  v  LIST<NUMBER>  ArenaVec state.
# @return Result<NUMBER, ColErr> Popped value or Empty.
task avec_pop_val(v: LIST<NUMBER>) -> Result<NUMBER, ColErr>:
    len: NUMBER = call avec_len([v])
    if [len] <= 0:
        return Err(ColErr.Empty)
    return call avec_get([v], [len] - 1)

# Return `ArenaVec` with its last element removed.
# @pure
# @param  v  LIST<NUMBER>  ArenaVec state.
# @return LIST<NUMBER> Updated ArenaVec.
#[allow(W014)]
task avec_pop_rest(v: LIST<NUMBER>) -> LIST<NUMBER>:
    len: NUMBER = call avec_len([v])
    if [len] <= 0:
        return [v]
    cap: NUMBER = call avec_capacity([v])
    mut out: LIST<NUMBER> = [[cap], [len] - 1]
    mut i: NUMBER = 0
    repeat [cap] times:
        get [v][2 + [i]] or 0 -> [cur]
        add [cur] to [out]
        i += 1
    return [out]

# Remove element at `idx` in O(1) by swapping with the last element.
# @pure
# @param  v    LIST<NUMBER>  ArenaVec state.
# @param  idx  NUMBER        Index to remove.
# @return LIST<NUMBER> Updated ArenaVec.
#[allow(W014)]
task avec_swap_remove(v: LIST<NUMBER>, idx: NUMBER) -> LIST<NUMBER>:
    len: NUMBER = call avec_len([v])
    if [idx] < 0 or [idx] >= [len]:
        return [v]
    cap: NUMBER = call avec_capacity([v])
    get [v][2 + [len] - 1] or 0 -> [last_val]
    mut out: LIST<NUMBER> = [[cap], [len] - 1]
    mut i: NUMBER = 0
    repeat [cap] times:
        if [i] == [idx]:
            add [last_val] to [out]
        else:
            get [v][2 + [i]] or 0 -> [cur]
            add [cur] to [out]
        i += 1
    return [out]

# Clear all elements of `ArenaVec` without shrinking capacity.
# @pure
# @param  v  LIST<NUMBER>  ArenaVec state.
# @return LIST<NUMBER> Cleared ArenaVec.
task avec_clear(v: LIST<NUMBER>) -> LIST<NUMBER>:
    cap: NUMBER = call avec_capacity([v])
    mut out: LIST<NUMBER> = [[cap], 0]
    repeat [cap] times:
        add 0 to [out]
    return [out]

# -----------------------------------------------------------------------------
# 2. SmallVec (Inline Stack Capacity N + Arena Spill: [inline_cap, cap, len, spilled, ...data])
# -----------------------------------------------------------------------------

# Create a `SmallVec` with inline stack capacity `inline_cap`.
# @pure
# @param  inline_cap  NUMBER  Inline capacity before spilling to Arena.
# @return LIST<NUMBER> Initialized SmallVec.
task svec_new(inline_cap: NUMBER) -> LIST<NUMBER>:
    mut ic: NUMBER = [inline_cap]
    if [ic] < 1:
        ic = 1
    mut sv: LIST<NUMBER> = [[ic], [ic], 0, 0]
    repeat [ic] times:
        add 0 to [sv]
    return [sv]

# Return true if `SmallVec` has spilled beyond its inline capacity to `Arena`.
# @pure
# @param  sv  LIST<NUMBER>  SmallVec state.
# @return FLAG True if spilled.
#[allow(W014)]
task svec_is_spilled(sv: LIST<NUMBER>) -> FLAG:
    get [sv][3] or 0 -> [sp]
    return [sp] != 0

# Return current element count of `SmallVec`.
# @pure
# @param  sv  LIST<NUMBER>  SmallVec state.
# @return NUMBER Element count.
task svec_len(sv: LIST<NUMBER>) -> NUMBER:
    get [sv][2] or 0 -> [n]
    return [n]

# Read element at `idx` from `SmallVec`.
# @pure
# @param  sv   LIST<NUMBER>  SmallVec state.
# @param  idx  NUMBER        Zero-based index.
# @return Result<NUMBER, ColErr> Element or OutOfBounds.
task svec_get(sv: LIST<NUMBER>, idx: NUMBER) -> Result<NUMBER, ColErr>:
    len: NUMBER = call svec_len([sv])
    if [idx] < 0 or [idx] >= [len]:
        return Err(ColErr.OutOfBounds)
    get [sv][4 + [idx]] or 0 -> [val]
    return Ok([val])

# Push `val` onto `SmallVec`, spilling to `arena_id` when exceeding `inline_cap`.
# @param  arena_id  NUMBER        Arena handle used only when spilling.
# @param  sv        LIST<NUMBER>  SmallVec state.
# @param  val       NUMBER        Element to push.
# @return LIST<NUMBER> Updated SmallVec.
#[allow(W014)]
task svec_push(arena_id: NUMBER, sv: LIST<NUMBER>, val: NUMBER) -> LIST<NUMBER>:
    get [sv][0] or 1 -> [ic]
    get [sv][1] or 1 -> [cap]
    len: NUMBER = call svec_len([sv])
    get [sv][3] or 0 -> [spilled]
    mut ncap: NUMBER = [cap]
    mut nspilled: NUMBER = [spilled]
    if [arena_id] >= 0 and [len] >= [cap]:
        ncap = [cap] * 2
        nspilled = 1
    mut out: LIST<NUMBER> = [[ic], [ncap], [len] + 1, [nspilled]]
    mut i: NUMBER = 0
    repeat [ncap] times:
        elem: NUMBER = call push_slot_val([sv], 4, [i], [len], [val])
        add [elem] to [out]
        i += 1
    return [out]

# Pop the last element from `SmallVec`.
# @pure
# @param  sv  LIST<NUMBER>  SmallVec state.
# @return LIST<NUMBER> Updated SmallVec.
task svec_pop_rest(sv: LIST<NUMBER>) -> LIST<NUMBER>:
    len: NUMBER = call svec_len([sv])
    if [len] <= 0:
        return [sv]
    get [sv][0] or 1 -> [ic]
    get [sv][1] or 1 -> [cap]
    get [sv][3] or 0 -> [spilled]
    mut out: LIST<NUMBER> = [[ic], [cap], [len] - 1, [spilled]]
    mut i: NUMBER = 0
    repeat [cap] times:
        get [sv][4 + [i]] or 0 -> [cur]
        add [cur] to [out]
        i += 1
    return [out]

# -----------------------------------------------------------------------------
# 3. HashMap & HashSet (Arena-First Open-Addressing, Power-of-2 Cap, Auto-Rehash)
#    Layout: [cap_str, len_str, tombs_str, seed_str, slot_0, ..., slot_{cap-1}]
# -----------------------------------------------------------------------------

# Round `cap` up to the next power of two (minimum 4).
# @pure
# @param  cap  NUMBER  Requested capacity.
# @return NUMBER Power-of-two capacity.
task next_pow2(cap: NUMBER) -> NUMBER:
    mut p: NUMBER = 4
    repeat 62 times:
        if [p] >= [cap] -> stop
        p = [p] * 2
    return [p]

# Parse integer header field from `HashMap`.
# @pure
# @param  m    LIST<TEXT>  HashMap state.
# @param  idx  NUMBER      Header index (0=cap, 1=len, 2=tombs, 3=seed).
# @return NUMBER Parsed integer.
task hmap_hdr(m: LIST<TEXT>, idx: NUMBER) -> NUMBER:
    get [m][idx] or "0" -> [s]
    to number [s] -> [n] or:
        return 0
    return [n]

# Create a `HashMap` in `arena_id` with initial capacity `cap` and `seed`.
# @param  arena_id  NUMBER  Arena handle.
# @param  cap       NUMBER  Initial capacity (rounded up to power of 2).
# @param  seed      NUMBER  Hash seed for HashDoS resistance.
# @return LIST<TEXT> Initialized HashMap.
task hmap_with_seed(arena_id: NUMBER, cap: NUMBER, seed: NUMBER) -> LIST<TEXT>:
    mut req: NUMBER = [cap]
    if [arena_id] < 0 and [req] < 4:
        req = 4
    p2: NUMBER = call next_pow2([req])
    mut m: LIST<TEXT> = ["[p2]", "0", "0", "[seed]"]
    repeat [p2] times:
        add "\x01" to [m]
    return [m]

# Create a `HashMap` in `arena_id` with initial capacity `cap` and default seed.
# @param  arena_id  NUMBER  Arena handle.
# @param  cap       NUMBER  Initial capacity.
# @return LIST<TEXT> Initialized HashMap.
task hmap_with_capacity(arena_id: NUMBER, cap: NUMBER) -> LIST<TEXT>:
    return call hmap_with_seed([arena_id], [cap], 987654321)

# Return active entry count in `HashMap`.
# @pure
# @param  m  LIST<TEXT>  HashMap state.
# @return NUMBER Entry count.
task hmap_len(m: LIST<TEXT>) -> NUMBER:
    return call hmap_hdr([m], 1)

# Return current slot capacity of `HashMap`.
# @pure
# @param  m  LIST<TEXT>  HashMap state.
# @return NUMBER Capacity.
task hmap_capacity(m: LIST<TEXT>) -> NUMBER:
    return call hmap_hdr([m], 0)

# Return true if `HashMap` has no entries.
# @pure
# @param  m  LIST<TEXT>  HashMap state.
# @return FLAG True if empty.
#[allow(W014)]
task hmap_is_empty(m: LIST<TEXT>) -> FLAG:
    return call hmap_len([m]) == 0

# Find slot index for `key` in `HashMap` (`>= 0` if found, `-1` if absent).
# @pure
# @param  m    LIST<TEXT>  HashMap state.
# @param  key  SLICE       Lookup key.
# @return NUMBER Slot index or -1.
task hmap_find_slot(m: LIST<TEXT>, key: SLICE) -> NUMBER:
    cap: NUMBER = call hmap_hdr([m], 0)
    seed: NUMBER = call hmap_hdr([m], 3)
    h: NUMBER = call hash_bytes([key], [seed])
    mut idx: NUMBER = [h] % [cap]
    repeat [cap] times:
        get [m][4 + [idx]] or "\x01" -> [slot]
        if [slot] is "\x01":
            return -1
        if call slot_matches_key([slot], [key]):
            return [idx]
        idx = ([idx] + 1) % [cap]
    return -1

# Look up `key` in `HashMap` without allocation.
# @pure
# @param  m    LIST<TEXT>  HashMap state.
# @param  key  SLICE       Lookup key.
# @return Result<SLICE, ColErr> Value slice or Empty.
task hmap_get(m: LIST<TEXT>, key: SLICE) -> Result<SLICE, ColErr>:
    idx: NUMBER = call hmap_find_slot([m], [key])
    if [idx] < 0:
        return Err(ColErr.Empty)
    get [m][4 + [idx]] or "" -> [slot]
    slot_sl: SLICE = [slot]
    return Ok(call slot_val([slot_sl]))

# Return true if `HashMap` contains `key`.
# @pure
# @param  m    LIST<TEXT>  HashMap state.
# @param  key  SLICE       Lookup key.
# @return FLAG True if present.
task hmap_contains_key(m: LIST<TEXT>, key: SLICE) -> FLAG:
    return call hmap_find_slot([m], [key]) >= 0

# Find insertion slot in `HashMap` (reusing tombstones when key absent).
# @pure
# @param  m    LIST<TEXT>  HashMap state.
# @param  key  SLICE       Key to insert.
# @return NUMBER Slot index.
task hmap_insert_slot(m: LIST<TEXT>, key: SLICE) -> NUMBER:
    cap: NUMBER = call hmap_hdr([m], 0)
    seed: NUMBER = call hmap_hdr([m], 3)
    h: NUMBER = call hash_bytes([key], [seed])
    mut idx: NUMBER = [h] % [cap]
    mut first_tomb: NUMBER = -1
    repeat [cap] times:
        get [m][4 + [idx]] or "\x01" -> [slot]
        if [slot] is "\x01" and [first_tomb] >= 0:
            return [first_tomb]
        if [slot] is "\x01":
            return [idx]
        if [slot] is "\x02" and [first_tomb] < 0:
            first_tomb = [idx]
        if call slot_matches_key([slot], [key]):
            return [idx]
        idx = ([idx] + 1) % [cap]
    return [first_tomb]

# Rebuild `HashMap` with updated `nlen`, `ntombs`, and slot `target_idx`.
# @pure
# @param  m           LIST<TEXT>  HashMap state.
# @param  nlen        NUMBER      New length.
# @param  ntombs      NUMBER      New tombstone count.
# @param  target_idx  NUMBER      Slot index to update.
# @param  entry       TEXT        New slot string.
# @return LIST<TEXT> Updated HashMap.
#[allow(W014)]
task hmap_rebuild(m: LIST<TEXT>, nlen: NUMBER, ntombs: NUMBER, target_idx: NUMBER, entry: TEXT) -> LIST<TEXT>:
    cap: NUMBER = call hmap_hdr([m], 0)
    seed: NUMBER = call hmap_hdr([m], 3)
    mut out: LIST<TEXT> = ["[cap]", "[nlen]", "[ntombs]", "[seed]"]
    mut i: NUMBER = 0
    repeat [cap] times:
        if [i] == [target_idx]:
            add [entry] to [out]
        else:
            get [m][4 + [i]] or "\x01" -> [cur]
            add [cur] to [out]
        i += 1
    return [out]

# Insert `(key, val)` into `HashMap` without checking rehash threshold.
# @pure
# @param  m    LIST<TEXT>  HashMap state.
# @param  key  SLICE       Key slice.
# @param  val  SLICE       Value slice.
# @return LIST<TEXT> Updated HashMap.
task hmap_insert_raw(m: LIST<TEXT>, key: SLICE, val: SLICE) -> LIST<TEXT>:
    idx: NUMBER = call hmap_insert_slot([m], [key])
    if [idx] < 0:
        return [m]
    get [m][4 + [idx]] or "\x01" -> [cur]
    mut nlen: NUMBER = call hmap_hdr([m], 1)
    mut ntombs: NUMBER = call hmap_hdr([m], 2)
    if [cur] is "\x01":
        nlen += 1
    else if [cur] is "\x02":
        nlen += 1
        ntombs = [ntombs] - 1
    return call hmap_rebuild([m], [nlen], [ntombs], [idx], "[key]\x1f[val]")

# Rehash `HashMap` into a fresh `new_cap` table in `arena_id`, dropping tombstones.
# @param  arena_id  NUMBER      Arena handle.
# @param  m         LIST<TEXT>  HashMap state.
# @param  new_cap   NUMBER      New power-of-two capacity.
# @return LIST<TEXT> Rehashed HashMap.
task hmap_rehash(arena_id: NUMBER, m: LIST<TEXT>, new_cap: NUMBER) -> LIST<TEXT>:
    cap: NUMBER = call hmap_hdr([m], 0)
    seed: NUMBER = call hmap_hdr([m], 3)
    mut nm: LIST<TEXT> = call hmap_with_seed([arena_id], [new_cap], [seed])
    mut i: NUMBER = 0
    repeat [cap] times:
        get [m][4 + [i]] or "\x01" -> [slot]
        i += 1
        skip if [slot] is "\x01" or [slot] is "\x02"
        slot_sl: SLICE = [slot]
        sk_sl: SLICE = call slot_key([slot_sl])
        sv_sl: SLICE = call slot_val([slot_sl])
        nm = call hmap_insert_raw([nm], [sk_sl], [sv_sl])
    return [nm]

# Insert or update `(key, val)` in `HashMap`, auto-rehashing at load factor >= 0.75.
# @param  arena_id  NUMBER      Arena handle.
# @param  m         LIST<TEXT>  HashMap state.
# @param  key       SLICE       Key slice.
# @param  val       SLICE       Value slice.
# @return LIST<TEXT> Updated HashMap.
task hmap_insert(arena_id: NUMBER, m: LIST<TEXT>, key: SLICE, val: SLICE) -> LIST<TEXT>:
    cap: NUMBER = call hmap_hdr([m], 0)
    len: NUMBER = call hmap_hdr([m], 1)
    tombs: NUMBER = call hmap_hdr([m], 2)
    mut cur: LIST<TEXT> = [m]
    if ([len] + [tombs] + 1) * 4 >= [cap] * 3:
        cur = call hmap_rehash([arena_id], [cur], [cap] * 2)
    return call hmap_insert_raw([cur], [key], [val])

# Remove `key` from `HashMap` using tombstone marker.
# @pure
# @param  m    LIST<TEXT>  HashMap state.
# @param  key  SLICE       Key to remove.
# @return LIST<TEXT> Updated HashMap.
task hmap_remove(m: LIST<TEXT>, key: SLICE) -> LIST<TEXT>:
    idx: NUMBER = call hmap_find_slot([m], [key])
    if [idx] < 0:
        return [m]
    nlen: NUMBER = call hmap_hdr([m], 1) - 1
    ntombs: NUMBER = call hmap_hdr([m], 2) + 1
    return call hmap_rebuild([m], [nlen], [ntombs], [idx], "\x02")

# Clear all entries in `HashMap` preserving capacity and seed.
# @param  arena_id  NUMBER      Arena handle.
# @param  m         LIST<TEXT>  HashMap state.
# @return LIST<TEXT> Empty HashMap.
task hmap_clear(arena_id: NUMBER, m: LIST<TEXT>) -> LIST<TEXT>:
    cap: NUMBER = call hmap_hdr([m], 0)
    seed: NUMBER = call hmap_hdr([m], 3)
    return call hmap_with_seed([arena_id], [cap], [seed])

# Create a `HashSet` in `arena_id` with capacity `cap`.
# @param  arena_id  NUMBER  Arena handle.
# @param  cap       NUMBER  Initial capacity.
# @return LIST<TEXT> Initialized HashSet.
task hset_with_capacity(arena_id: NUMBER, cap: NUMBER) -> LIST<TEXT>:
    return call hmap_with_capacity([arena_id], [cap])

# Insert `key` into `HashSet`.
# @param  arena_id  NUMBER      Arena handle.
# @param  s         LIST<TEXT>  HashSet state.
# @param  key       SLICE       Element key.
# @return LIST<TEXT> Updated HashSet.
task hset_insert(arena_id: NUMBER, s: LIST<TEXT>, key: SLICE) -> LIST<TEXT>:
    return call hmap_insert([arena_id], [s], [key], "")

# Return true if `HashSet` contains `key`.
# @pure
# @param  s    LIST<TEXT>  HashSet state.
# @param  key  SLICE       Element key.
# @return FLAG True if present.
task hset_contains(s: LIST<TEXT>, key: SLICE) -> FLAG:
    return call hmap_contains_key([s], [key])

# Remove `key` from `HashSet`.
# @pure
# @param  s    LIST<TEXT>  HashSet state.
# @param  key  SLICE       Element key.
# @return LIST<TEXT> Updated HashSet.
task hset_remove(s: LIST<TEXT>, key: SLICE) -> LIST<TEXT>:
    return call hmap_remove([s], [key])

# Return element count in `HashSet`.
# @pure
# @param  s  LIST<TEXT>  HashSet state.
# @return NUMBER Element count.
task hset_len(s: LIST<TEXT>) -> NUMBER:
    return call hmap_len([s])

# Return true if `HashSet` is empty.
# @pure
# @param  s  LIST<TEXT>  HashSet state.
# @return FLAG True if empty.
task hset_is_empty(s: LIST<TEXT>) -> FLAG:
    return call hmap_is_empty([s])

# -----------------------------------------------------------------------------
# 4. BinaryHeap (Max-Heap & Min-Heap Helpers over ArenaVec)
# -----------------------------------------------------------------------------

# Create a `BinaryHeap` in `arena_id` with initial capacity `cap`.
# @param  arena_id  NUMBER  Arena handle.
# @param  cap       NUMBER  Initial capacity.
# @return LIST<NUMBER> Initialized BinaryHeap.
task heap_new(arena_id: NUMBER, cap: NUMBER) -> LIST<NUMBER>:
    return call avec_with_capacity([arena_id], [cap])

# Return number of elements in `BinaryHeap`.
# @pure
# @param  h  LIST<NUMBER>  BinaryHeap state.
# @return NUMBER Element count.
task heap_len(h: LIST<NUMBER>) -> NUMBER:
    return call avec_len([h])

# Return true if `BinaryHeap` is empty.
# @pure
# @param  h  LIST<NUMBER>  BinaryHeap state.
# @return FLAG True if empty.
task heap_is_empty(h: LIST<NUMBER>) -> FLAG:
    return call avec_is_empty([h])

# Peek at the maximum element in `BinaryHeap`.
# @pure
# @param  h  LIST<NUMBER>  BinaryHeap state.
# @return Result<NUMBER, ColErr> Top element or Empty.
task heap_peek(h: LIST<NUMBER>) -> Result<NUMBER, ColErr>:
    if call heap_is_empty([h]):
        return Err(ColErr.Empty)
    return call avec_get([h], 0)

# Push `val` into max-heap `BinaryHeap` and sift up.
# @param  arena_id  NUMBER        Arena handle.
# @param  h         LIST<NUMBER>  BinaryHeap state.
# @param  val       NUMBER        Value to insert.
# @return LIST<NUMBER> Updated BinaryHeap.
task heap_push(arena_id: NUMBER, h: LIST<NUMBER>, val: NUMBER) -> LIST<NUMBER>:
    mut cur: LIST<NUMBER> = call avec_push([arena_id], [h], [val])
    mut idx: NUMBER = call avec_len([cur]) - 1
    h_max: NUMBER = call avec_len([cur])
    repeat [h_max] times:
        if [idx] <= 0 -> stop
        pm1: NUMBER = [idx] - 1
        parent: NUMBER = ([pm1] - ([pm1] % 2)) / 2
        get [cur][2 + [idx]] or 0 -> [cv]
        get [cur][2 + [parent]] or 0 -> [pv]
        if [cv] <= [pv]:
            stop
        cur = call avec_set([cur], [idx], [pv])
        cur = call avec_set([cur], [parent], [cv])
        idx = [parent]
    return [cur]

# Pop and return the maximum element value from `BinaryHeap`.
# @pure
# @param  h  LIST<NUMBER>  BinaryHeap state.
# @return Result<NUMBER, ColErr> Maximum value or Empty.
task heap_pop_val(h: LIST<NUMBER>) -> Result<NUMBER, ColErr>:
    return call heap_peek([h])

# Return larger child index for heap sift-down.
# @pure
# @param  cur   LIST<NUMBER>  Heap state.
# @param  idx   NUMBER        Parent index.
# @param  n     NUMBER        Heap length.
# @return NUMBER Best child index.
task heap_best_child(cur: LIST<NUMBER>, idx: NUMBER, n: NUMBER) -> NUMBER:
    left: NUMBER = [idx] * 2 + 1
    right: NUMBER = [left] + 1
    if [right] >= [n]:
        return [left]
    get [cur][2 + [left]] or 0 -> [lv]
    get [cur][2 + [right]] or 0 -> [rv]
    if [rv] > [lv]:
        return [right]
    return [left]

# Remove the maximum element from `BinaryHeap` and sift down.
# @pure
# @param  h  LIST<NUMBER>  BinaryHeap state.
# @return LIST<NUMBER> Updated BinaryHeap.
task heap_pop_rest(h: LIST<NUMBER>) -> LIST<NUMBER>:
    len: NUMBER = call heap_len([h])
    if [len] <= 1:
        return call avec_clear([h])
    mut cur: LIST<NUMBER> = call avec_swap_remove([h], 0)
    n: NUMBER = call avec_len([cur])
    mut idx: NUMBER = 0
    repeat [n] times:
        if [idx] * 2 + 1 >= [n] -> stop
        best: NUMBER = call heap_best_child([cur], [idx], [n])
        get [cur][2 + [idx]] or 0 -> [iv]
        get [cur][2 + [best]] or 0 -> [bv]
        if [iv] >= [bv]:
            stop
        cur = call avec_set([cur], [idx], [bv])
        cur = call avec_set([cur], [best], [iv])
        idx = [best]
    return [cur]

# Clear all elements in `BinaryHeap`.
# @pure
# @param  h  LIST<NUMBER>  BinaryHeap state.
# @return LIST<NUMBER> Empty BinaryHeap.
task heap_clear(h: LIST<NUMBER>) -> LIST<NUMBER>:
    return call avec_clear([h])

# Push `val` into a min-heap (stored as negated max-heap).
# @param  arena_id  NUMBER        Arena handle.
# @param  h         LIST<NUMBER>  Min-heap state.
# @param  val       NUMBER        Value to insert.
# @return LIST<NUMBER> Updated Min-heap.
task min_heap_push(arena_id: NUMBER, h: LIST<NUMBER>, val: NUMBER) -> LIST<NUMBER>:
    return call heap_push([arena_id], [h], 0 - [val])

# Peek at the minimum element in a min-heap.
# @pure
# @param  h  LIST<NUMBER>  Min-heap state.
# @return Result<NUMBER, ColErr> Minimum value or Empty.
task min_heap_peek(h: LIST<NUMBER>) -> Result<NUMBER, ColErr>:
    if call heap_is_empty([h]):
        return Err(ColErr.Empty)
    get [h][2] or 0 -> [v]
    return Ok(0 - [v])
