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

# -----------------------------------------------------------------------------
# 5. HashMap Entry API (Single-Probe, No Double-Hashing)
# -----------------------------------------------------------------------------

# Single-probe `HashMap` `get_or_insert`: rehashes if needed, probes once, and
# inserts `default_val` only when `key` is absent.
# @param  arena_id     NUMBER      Arena handle.
# @param  m            LIST<TEXT>  HashMap state.
# @param  key          SLICE       Lookup/insert key.
# @param  default_val  SLICE       Default value if absent.
# @return LIST<TEXT> Updated HashMap.
task hmap_get_or_insert(arena_id: NUMBER, m: LIST<TEXT>, key: SLICE, default_val: SLICE) -> LIST<TEXT>:
    cap: NUMBER = call hmap_hdr([m], 0)
    len: NUMBER = call hmap_hdr([m], 1)
    tombs: NUMBER = call hmap_hdr([m], 2)
    mut cur: LIST<TEXT> = [m]
    if ([len] + [tombs] + 1) * 4 >= [cap] * 3:
        cur = call hmap_rehash([arena_id], [cur], [cap] * 2)
    idx: NUMBER = call hmap_insert_slot([cur], [key])
    if [idx] < 0:
        return [cur]
    get [cur][4 + [idx]] or "\x01" -> [slot]
    if not ([slot] is "\x01") and not ([slot] is "\x02"):
        return [cur]
    nlen: NUMBER = call hmap_hdr([cur], 1) + 1
    mut ntombs: NUMBER = call hmap_hdr([cur], 2)
    if [slot] is "\x02":
        ntombs = [ntombs] - 1
    return call hmap_rebuild([cur], [nlen], [ntombs], [idx], "[key]\x1f[default_val]")

# Single-probe `HashMap` numeric counter update (`entry(key).or_insert(0) += delta`).
# @param  arena_id  NUMBER      Arena handle.
# @param  m         LIST<TEXT>  HashMap state.
# @param  key       SLICE       Counter key.
# @param  delta     NUMBER      Increment delta.
# @return LIST<TEXT> Updated HashMap.
task hmap_entry_inc(arena_id: NUMBER, m: LIST<TEXT>, key: SLICE, delta: NUMBER) -> LIST<TEXT>:
    cap: NUMBER = call hmap_hdr([m], 0)
    len: NUMBER = call hmap_hdr([m], 1)
    tombs: NUMBER = call hmap_hdr([m], 2)
    mut cur: LIST<TEXT> = [m]
    if ([len] + [tombs] + 1) * 4 >= [cap] * 3:
        cur = call hmap_rehash([arena_id], [cur], [cap] * 2)
    idx: NUMBER = call hmap_insert_slot([cur], [key])
    if [idx] < 0:
        return [cur]
    get [cur][4 + [idx]] or "\x01" -> [slot]
    nlen: NUMBER = call hmap_hdr([cur], 1)
    ntombs: NUMBER = call hmap_hdr([cur], 2)
    if [slot] is "\x01":
        return call hmap_rebuild([cur], [nlen] + 1, [ntombs], [idx], "[key]\x1f[delta]")
    if [slot] is "\x02":
        return call hmap_rebuild([cur], [nlen] + 1, [ntombs] - 1, [idx], "[key]\x1f[delta]")
    slot_sl: SLICE = [slot]
    vs: SLICE = call slot_val([slot_sl])
    vs_txt: TEXT = "[vs]"
    to number [vs_txt] -> [v] or:
        return [cur]
    nv: NUMBER = [v] + [delta]
    return call hmap_rebuild([cur], [nlen], [ntombs], [idx], "[key]\x1f[nv]")

# -----------------------------------------------------------------------------
# 6. SlotMap (Generational Arena with O(1) Free-List & ABA Protection)
#    SlotKey packed in 40 bits (<= 53-bit exact mantissa): gen * 1048576 + idx
#    Layout: [cap, len, free_head, s0_state, s0_gen, s0_val_or_next, ...]
# -----------------------------------------------------------------------------

# Slot occupancy state enum (1-byte uint8_t tag, 0 padding).
#[derive(Debug, Eq, Clone)]
enum SlotState:
    Free
    Occupied

# Pack `(idx, gen)` into a single 40-bit exact `SlotKey` handle.
# @pure
# @param  idx  NUMBER  Slot index (0..1048575).
# @param  gen  NUMBER  Generation counter (1..1048575).
# @return NUMBER Packed SlotKey.
task slot_key_pack(idx: NUMBER, gen: NUMBER) -> NUMBER:
    return [gen] * 1048576 + [idx]

# Extract slot index from a packed `SlotKey`.
# @pure
# @param  key  NUMBER  Packed SlotKey.
# @return NUMBER Slot index.
task slot_key_idx(key: NUMBER) -> NUMBER:
    return [key] % 1048576

# Extract generation counter from a packed `SlotKey`.
# @pure
# @param  key  NUMBER  Packed SlotKey.
# @return NUMBER Generation counter.
task slot_key_gen(key: NUMBER) -> NUMBER:
    idx: NUMBER = [key] % 1048576
    return ([key] - [idx]) / 1048576

# Create a `SlotMap` in `arena_id` with initial capacity `cap`.
# @param  arena_id  NUMBER  Arena handle.
# @param  cap       NUMBER  Initial slot capacity.
# @return LIST<NUMBER> Initialized SlotMap.
task smap_with_capacity(arena_id: NUMBER, cap: NUMBER) -> LIST<NUMBER>:
    mut c: NUMBER = [cap]
    if [arena_id] < 0 or [c] < 4:
        c = 4
    mut sm: LIST<NUMBER> = [[c], 0, 0]
    mut i: NUMBER = 0
    repeat [c] times:
        add 0 to [sm]
        add 1 to [sm]
        if [i] + 1 < [c]:
            add [i] + 1 to [sm]
        else:
            add -1 to [sm]
        i += 1
    return [sm]

# Return active entry count in `SlotMap`.
# @pure
# @param  sm  LIST<NUMBER>  SlotMap state.
# @return NUMBER Active element count.
task smap_len(sm: LIST<NUMBER>) -> NUMBER:
    get [sm][1] or 0 -> [n]
    return [n]

# Return true if `SlotMap` is empty.
# @pure
# @param  sm  LIST<NUMBER>  SlotMap state.
# @return FLAG True if empty.
#[allow(W014)]
task smap_is_empty(sm: LIST<NUMBER>) -> FLAG:
    return call smap_len([sm]) == 0

# Compute the `SlotKey` that the next `smap_insert` call will assign.
# @pure
# @param  sm  LIST<NUMBER>  SlotMap state.
# @return NUMBER Next packed SlotKey.
task smap_next_key(sm: LIST<NUMBER>) -> NUMBER:
    get [sm][0] or 4 -> [cap]
    get [sm][2] or -1 -> [fhead]
    if [fhead] >= 0:
        get [sm][3 + [fhead] * 3 + 1] or 1 -> [g]
        return call slot_key_pack([fhead], [g])
    return call slot_key_pack([cap], 1)

# Replace a single slot triple in `SlotMap` (rebuilding list).
# @pure
# @param  sm   LIST<NUMBER>  SlotMap state.
# @param  pos  NUMBER        Absolute index in list.
# @param  val  NUMBER        New value.
# @return LIST<NUMBER> Updated SlotMap.
#[allow(W014)]
task smap_set_raw(sm: LIST<NUMBER>, pos: NUMBER, val: NUMBER) -> LIST<NUMBER>:
    n: NUMBER = count of [sm]
    mut out: LIST<NUMBER> = []
    mut i: NUMBER = 0
    repeat [n] times:
        if [i] == [pos]:
            add [val] to [out]
        else:
            get [sm][i] or 0 -> [cur]
            add [cur] to [out]
        i += 1
    return [out]

# Grow `SlotMap` capacity 2x in `arena_id` and link new slots into free-list.
# @param  arena_id  NUMBER        Arena handle.
# @param  sm        LIST<NUMBER>  SlotMap state.
# @return LIST<NUMBER> Grown SlotMap.
task smap_grow(arena_id: NUMBER, sm: LIST<NUMBER>) -> LIST<NUMBER>:
    get [sm][0] or 4 -> [cap]
    get [sm][1] or 0 -> [len]
    get [sm][2] or -1 -> [fhead]
    mut ncap: NUMBER = [cap] * 2
    if [arena_id] < 0 and [ncap] < 8:
        ncap = 8
    mut out: LIST<NUMBER> = [[ncap], [len], [cap]]
    mut i: NUMBER = 0
    repeat [cap] * 3 times:
        get [sm][3 + [i]] or 0 -> [cur]
        add [cur] to [out]
        i += 1
    mut j: NUMBER = [cap]
    repeat [cap] times:
        add 0 to [out]
        add 1 to [out]
        if [j] + 1 < [ncap]:
            add [j] + 1 to [out]
        else:
            add [fhead] to [out]
        j += 1
    return [out]

# Insert `val` into `SlotMap` in O(1) (growing in `arena_id` only if free-list empty).
# @param  arena_id  NUMBER        Arena handle.
# @param  sm        LIST<NUMBER>  SlotMap state.
# @param  val       NUMBER        Value to store.
# @return LIST<NUMBER> Updated SlotMap.
task smap_insert(arena_id: NUMBER, sm: LIST<NUMBER>, val: NUMBER) -> LIST<NUMBER>:
    get [sm][2] or -1 -> [fhead]
    mut cur: LIST<NUMBER> = [sm]
    mut idx: NUMBER = [fhead]
    if [idx] < 0:
        cur = call smap_grow([arena_id], [cur])
        get [cur][2] or -1 -> [nf]
        idx = [nf]
    get [cur][1] or 0 -> [len]
    get [cur][3 + [idx] * 3 + 2] or -1 -> [next_free]
    cur = call smap_set_raw([cur], 1, [len] + 1)
    cur = call smap_set_raw([cur], 2, [next_free])
    cur = call smap_set_raw([cur], 3 + [idx] * 3, 1)
    return call smap_set_raw([cur], 3 + [idx] * 3 + 2, [val])

# Look up `key` in `SlotMap`, checking bounds, occupancy, and generation (ABA-safe).
# @pure
# @param  sm   LIST<NUMBER>  SlotMap state.
# @param  key  NUMBER        Packed SlotKey.
# @return Result<NUMBER, ColErr> Stored value or Empty.
#[allow(W014)]
task smap_get(sm: LIST<NUMBER>, key: NUMBER) -> Result<NUMBER, ColErr>:
    get [sm][0] or 0 -> [cap]
    idx: NUMBER = call slot_key_idx([key])
    gen: NUMBER = call slot_key_gen([key])
    if [idx] < 0 or [idx] >= [cap]:
        return Err(ColErr.Empty)
    get [sm][3 + [idx] * 3] or 0 -> [st]
    get [sm][3 + [idx] * 3 + 1] or 0 -> [sgen]
    if [st] != 1 or [sgen] != [gen]:
        return Err(ColErr.Empty)
    get [sm][3 + [idx] * 3 + 2] or 0 -> [val]
    return Ok([val])

# Return true if `key` is currently valid and occupied in `SlotMap`.
# @pure
# @param  sm   LIST<NUMBER>  SlotMap state.
# @param  key  NUMBER        Packed SlotKey.
# @return FLAG True if present and generation matches.
task smap_contains_key(sm: LIST<NUMBER>, key: NUMBER) -> FLAG:
    return call smap_get([sm], [key]).is_ok()

# Update value at `key` in-place if generation matches.
# @pure
# @param  sm   LIST<NUMBER>  SlotMap state.
# @param  key  NUMBER        Packed SlotKey.
# @param  val  NUMBER        New value.
# @return LIST<NUMBER> Updated SlotMap.
task smap_set(sm: LIST<NUMBER>, key: NUMBER, val: NUMBER) -> LIST<NUMBER>:
    if not call smap_contains_key([sm], [key]):
        return [sm]
    idx: NUMBER = call slot_key_idx([key])
    return call smap_set_raw([sm], 3 + [idx] * 3 + 2, [val])

# Remove `key` from `SlotMap`, increment generation (invalidating stale handles),
# and push slot onto internal free-list.
# @pure
# @param  sm   LIST<NUMBER>  SlotMap state.
# @param  key  NUMBER        Packed SlotKey.
# @return LIST<NUMBER> Updated SlotMap.
task smap_remove(sm: LIST<NUMBER>, key: NUMBER) -> LIST<NUMBER>:
    if not call smap_contains_key([sm], [key]):
        return [sm]
    idx: NUMBER = call slot_key_idx([key])
    get [sm][1] or 1 -> [len]
    get [sm][2] or -1 -> [fhead]
    get [sm][3 + [idx] * 3 + 1] or 1 -> [gen]
    ngen: NUMBER = ([gen] % 1048575) + 1
    mut cur: LIST<NUMBER> = call smap_set_raw([sm], 1, [len] - 1)
    cur = call smap_set_raw([cur], 2, [idx])
    cur = call smap_set_raw([cur], 3 + [idx] * 3, 0)
    cur = call smap_set_raw([cur], 3 + [idx] * 3 + 1, [ngen])
    return call smap_set_raw([cur], 3 + [idx] * 3 + 2, [fhead])

# Collect all active values in `SlotMap` in slot order (`iter()`).
# @pure
# @param  sm  LIST<NUMBER>  SlotMap state.
# @return LIST<NUMBER> Active values.
#[allow(W014)]
task smap_iter_vals(sm: LIST<NUMBER>) -> LIST<NUMBER>:
    get [sm][0] or 0 -> [cap]
    mut out: LIST<NUMBER> = []
    mut i: NUMBER = 0
    repeat [cap] times:
        get [sm][3 + [i] * 3] or 0 -> [st]
        if [st] == 1:
            get [sm][3 + [i] * 3 + 2] or 0 -> [v]
            add [v] to [out]
        i += 1
    return [out]

# Clear all active entries in `SlotMap` while preserving capacity.
# @param  arena_id  NUMBER        Arena handle.
# @param  sm        LIST<NUMBER>  SlotMap state.
# @return LIST<NUMBER> Cleared SlotMap.
task smap_clear(arena_id: NUMBER, sm: LIST<NUMBER>) -> LIST<NUMBER>:
    get [sm][0] or 4 -> [cap]
    return call smap_with_capacity([arena_id], [cap])

# -----------------------------------------------------------------------------
# 7. IndexMap (Insertion-Order Preserving Map: O(1) Lookup + Dense Array)
#    Layout: [cap, len, tombs, seed, ...buckets(cap), ...dense_entries(len)]
#    Buckets store "-1" (empty), "-2" (tombstone), or "[dense_idx]".
# -----------------------------------------------------------------------------

# Create an `IndexMap` in `arena_id` with initial capacity `cap` and `seed`.
# @param  arena_id  NUMBER  Arena handle.
# @param  cap       NUMBER  Initial bucket capacity.
# @param  seed      NUMBER  Hash seed.
# @return LIST<TEXT> Initialized IndexMap.
task imap_with_seed(arena_id: NUMBER, cap: NUMBER, seed: NUMBER) -> LIST<TEXT>:
    mut req: NUMBER = [cap]
    if [arena_id] < 0 and [req] < 4:
        req = 4
    p2: NUMBER = call next_pow2([req])
    mut m: LIST<TEXT> = ["[p2]", "0", "0", "[seed]"]
    repeat [p2] times:
        add "-1" to [m]
    return [m]

# Create an `IndexMap` in `arena_id` with default seed.
# @param  arena_id  NUMBER  Arena handle.
# @param  cap       NUMBER  Initial bucket capacity.
# @return LIST<TEXT> Initialized IndexMap.
task imap_with_capacity(arena_id: NUMBER, cap: NUMBER) -> LIST<TEXT>:
    return call imap_with_seed([arena_id], [cap], 987654321)

# Return entry count in `IndexMap`.
# @pure
# @param  m  LIST<TEXT>  IndexMap state.
# @return NUMBER Entry count.
task imap_len(m: LIST<TEXT>) -> NUMBER:
    return call hmap_hdr([m], 1)

# Return true if `IndexMap` is empty.
# @pure
# @param  m  LIST<TEXT>  IndexMap state.
# @return FLAG True if empty.
#[allow(W014)]
task imap_is_empty(m: LIST<TEXT>) -> FLAG:
    return call imap_len([m]) == 0

# Check whether `IndexMap` bucket value `bval` points to `key`.
# @pure
# @param  m     LIST<TEXT>  IndexMap state.
# @param  bval  TEXT        Bucket string (`"-1"`, `"-2"`, or dense index).
# @param  cap   NUMBER      Bucket capacity.
# @param  key   SLICE       Lookup key.
# @return FLAG True if bucket points to `key`.
task imap_bucket_matches(m: LIST<TEXT>, bval: TEXT, cap: NUMBER, key: SLICE) -> FLAG:
    if [bval] is "-1" or [bval] is "-2":
        return false
    to number [bval] -> [didx] or:
        return false
    get [m][4 + [cap] + [didx]] or "" -> [entry]
    return call slot_matches_key([entry], [key])

# Find bucket index for `key` in `IndexMap` (`>= 0` if found, `-1` if absent).
# @pure
# @param  m    LIST<TEXT>  IndexMap state.
# @param  key  SLICE       Lookup key.
# @return NUMBER Bucket index (0..cap-1) or -1.
task imap_find_bucket(m: LIST<TEXT>, key: SLICE) -> NUMBER:
    cap: NUMBER = call hmap_hdr([m], 0)
    seed: NUMBER = call hmap_hdr([m], 3)
    h: NUMBER = call hash_bytes([key], [seed])
    mut bidx: NUMBER = [h] % [cap]
    repeat [cap] times:
        get [m][4 + [bidx]] or "-1" -> [bval]
        if [bval] is "-1":
            return -1
        if call imap_bucket_matches([m], [bval], [cap], [key]):
            return [bidx]
        bidx = ([bidx] + 1) % [cap]
    return -1

# Look up `key` in `IndexMap` in O(1).
# @pure
# @param  m    LIST<TEXT>  IndexMap state.
# @param  key  SLICE       Lookup key.
# @return Result<TEXT, ColErr> Value string or Empty.
task imap_get(m: LIST<TEXT>, key: SLICE) -> Result<TEXT, ColErr>:
    bidx: NUMBER = call imap_find_bucket([m], [key])
    if [bidx] < 0:
        return Err(ColErr.Empty)
    cap: NUMBER = call hmap_hdr([m], 0)
    get [m][4 + [bidx]] or "-1" -> [bval]
    to number [bval] -> [didx] or:
        return Err(ColErr.Empty)
    get [m][4 + [cap] + [didx]] or "" -> [entry]
    entry_sl: SLICE = [entry]
    vs: SLICE = call slot_val([entry_sl])
    return Ok("[vs]")

# Return true if `IndexMap` contains `key`.
# @pure
# @param  m    LIST<TEXT>  IndexMap state.
# @param  key  SLICE       Lookup key.
# @return FLAG True if present.
task imap_contains_key(m: LIST<TEXT>, key: SLICE) -> FLAG:
    return call imap_find_bucket([m], [key]) >= 0

# Return `"key\x1fval"` entry at insertion index `idx` in O(1).
# @pure
# @param  m    LIST<TEXT>  IndexMap state.
# @param  idx  NUMBER      Insertion-order index.
# @return Result<TEXT, ColErr> Entry string or OutOfBounds.
task imap_get_index(m: LIST<TEXT>, idx: NUMBER) -> Result<TEXT, ColErr>:
    len: NUMBER = call imap_len([m])
    if [idx] < 0 or [idx] >= [len]:
        return Err(ColErr.OutOfBounds)
    cap: NUMBER = call hmap_hdr([m], 0)
    get [m][4 + [cap] + [idx]] or "" -> [entry]
    return Ok([entry])

# Find bucket slot for inserting `key` in `IndexMap`.
# @pure
# @param  m    LIST<TEXT>  IndexMap state.
# @param  key  SLICE       Key to insert.
# @return NUMBER Target bucket index.
task imap_insert_bucket(m: LIST<TEXT>, key: SLICE) -> NUMBER:
    cap: NUMBER = call hmap_hdr([m], 0)
    seed: NUMBER = call hmap_hdr([m], 3)
    h: NUMBER = call hash_bytes([key], [seed])
    mut bidx: NUMBER = [h] % [cap]
    mut first_tomb: NUMBER = -1
    repeat [cap] times:
        get [m][4 + [bidx]] or "-1" -> [bval]
        if [bval] is "-1" and [first_tomb] >= 0:
            return [first_tomb]
        if [bval] is "-1":
            return [bidx]
        if [bval] is "-2" and [first_tomb] < 0:
            first_tomb = [bidx]
        if call imap_bucket_matches([m], [bval], [cap], [key]):
            return [bidx]
        bidx = ([bidx] + 1) % [cap]
    return [first_tomb]

# Rehash `IndexMap` buckets to `new_cap` in `arena_id`, preserving dense order.
# @param  arena_id  NUMBER      Arena handle.
# @param  m         LIST<TEXT>  IndexMap state.
# @param  new_cap   NUMBER      New power-of-two bucket capacity.
# @return LIST<TEXT> Rehashed IndexMap.
task imap_rehash(arena_id: NUMBER, m: LIST<TEXT>, new_cap: NUMBER) -> LIST<TEXT>:
    old_cap: NUMBER = call hmap_hdr([m], 0)
    len: NUMBER = call hmap_hdr([m], 1)
    seed: NUMBER = call hmap_hdr([m], 3)
    mut nm: LIST<TEXT> = call imap_with_seed([arena_id], [new_cap], [seed])
    mut i: NUMBER = 0
    repeat [len] times:
        get [m][4 + [old_cap] + [i]] or "" -> [entry]
        entry_sl: SLICE = [entry]
        k_sl: SLICE = call slot_key([entry_sl])
        bidx: NUMBER = call imap_insert_bucket([nm], [k_sl])
        nm = call lru_set_slot([nm], 4 + [bidx], "[i]")
        add [entry] to [nm]
        i += 1
    return call lru_set_slot([nm], 1, "[len]")

# Insert or update `(key, val)` in `IndexMap` preserving insertion order.
# @param  arena_id  NUMBER      Arena handle.
# @param  m         LIST<TEXT>  IndexMap state.
# @param  key       SLICE       Key slice.
# @param  val       SLICE       Value slice.
# @return LIST<TEXT> Updated IndexMap.
task imap_insert(arena_id: NUMBER, m: LIST<TEXT>, key: SLICE, val: SLICE) -> LIST<TEXT>:
    cap: NUMBER = call hmap_hdr([m], 0)
    len: NUMBER = call hmap_hdr([m], 1)
    tombs: NUMBER = call hmap_hdr([m], 2)
    mut cur: LIST<TEXT> = [m]
    if ([len] + [tombs] + 1) * 4 >= [cap] * 3:
        cur = call imap_rehash([arena_id], [cur], [cap] * 2)
    ncap: NUMBER = call hmap_hdr([cur], 0)
    bidx: NUMBER = call imap_insert_bucket([cur], [key])
    get [cur][4 + [bidx]] or "-1" -> [bval]
    if not ([bval] is "-1") and not ([bval] is "-2"):
        to number [bval] -> [didx] or:
            return [cur]
        return call lru_set_slot([cur], 4 + [ncap] + [didx], "[key]\x1f[val]")
    mut ntombs: NUMBER = call hmap_hdr([cur], 2)
    if [bval] is "-2":
        ntombs = [ntombs] - 1
    nlen: NUMBER = [len] + 1
    cur = call lru_set_slot([cur], 1, "[nlen]")
    cur = call lru_set_slot([cur], 2, "[ntombs]")
    cur = call lru_set_slot([cur], 4 + [bidx], "[len]")
    add "[key]\x1f[val]" to [cur]
    return [cur]

# Remove `key` from `IndexMap` in O(1) by swapping with the last dense entry.
# @pure
# @param  m    LIST<TEXT>  IndexMap state.
# @param  key  SLICE       Key to remove.
# @return LIST<TEXT> Updated IndexMap.
#[allow(W014)]
task imap_swap_remove(m: LIST<TEXT>, key: SLICE) -> LIST<TEXT>:
    bidx: NUMBER = call imap_find_bucket([m], [key])
    if [bidx] < 0:
        return [m]
    cap: NUMBER = call hmap_hdr([m], 0)
    len: NUMBER = call hmap_hdr([m], 1)
    tombs: NUMBER = call hmap_hdr([m], 2)
    seed: NUMBER = call hmap_hdr([m], 3)
    get [m][4 + [bidx]] or "-1" -> [bval]
    to number [bval] -> [didx] or:
        return [m]
    last_idx: NUMBER = [len] - 1
    mut cur: LIST<TEXT> = [m]
    if [didx] != [last_idx]:
        get [cur][4 + [cap] + [last_idx]] or "" -> [last_entry]
        le_sl: SLICE = [last_entry]
        lk_sl: SLICE = call slot_key([le_sl])
        lbidx: NUMBER = call imap_find_bucket([cur], [lk_sl])
        cur = call lru_set_slot([cur], 4 + [cap] + [didx], [last_entry])
        if [lbidx] >= 0:
            cur = call lru_set_slot([cur], 4 + [lbidx], "[didx]")
    cur = call lru_set_slot([cur], 4 + [bidx], "-2")
    ntombs: NUMBER = [tombs] + 1
    mut out: LIST<TEXT> = ["[cap]", "[last_idx]", "[ntombs]", "[seed]"]
    mut i: NUMBER = 0
    repeat [cap] + [last_idx] times:
        get [cur][4 + [i]] or "-1" -> [item]
        add [item] to [out]
        i += 1
    return [out]

# Remove `key` from `IndexMap` in O(n), preserving exact order of remaining entries.
# @pure
# @param  m    LIST<TEXT>  IndexMap state.
# @param  key  SLICE       Key to remove.
# @return LIST<TEXT> Updated IndexMap.
#[allow(W014)]
task imap_shift_remove(m: LIST<TEXT>, key: SLICE) -> LIST<TEXT>:
    bidx: NUMBER = call imap_find_bucket([m], [key])
    if [bidx] < 0:
        return [m]
    cap: NUMBER = call hmap_hdr([m], 0)
    len: NUMBER = call hmap_hdr([m], 1)
    seed: NUMBER = call hmap_hdr([m], 3)
    get [m][4 + [bidx]] or "-1" -> [bval]
    to number [bval] -> [didx] or:
        return [m]
    nlen: NUMBER = [len] - 1
    mut nm: LIST<TEXT> = ["[cap]", "[nlen]", "0", "[seed]"]
    repeat [cap] times:
        add "-1" to [nm]
    mut i: NUMBER = 0
    mut new_idx: NUMBER = 0
    repeat [len] times:
        if [i] != [didx]:
            get [m][4 + [cap] + [i]] or "" -> [entry]
            e_sl: SLICE = [entry]
            k_sl: SLICE = call slot_key([e_sl])
            nb: NUMBER = call imap_insert_bucket([nm], [k_sl])
            nm = call lru_set_slot([nm], 4 + [nb], "[new_idx]")
            add [entry] to [nm]
            new_idx += 1
        i += 1
    return [nm]
