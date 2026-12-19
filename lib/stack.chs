# lib/stack.chs - Stack-First, Fixed-Capacity Data Structures for chs-col
#
# Provides:
# - BitSet64: 0-allocation single-word bitset (bits 0..62) in a stack NUMBER.
# - BitSet: Multi-word bitset (62 bits/word) with union, intersect, difference.
# - RingBuf: O(1) fixed-capacity circular deque with wrap-around & overwrite.
# - FixedHashMap: Fixed-capacity open-addressing map with tombstone deletion.

import "./core.chs"

# -----------------------------------------------------------------------------
# 1. BitSet64 (0-Allocation Stack Word, Bits 0..62)
# -----------------------------------------------------------------------------

# Compute 2^bit for `bit` in 0..62 using repeated doubling.
# @pure
# @param  bit  NUMBER  Bit index (0..62).
# @return NUMBER Power of two mask.
#[allow(W014)]
task pow2_63(bit: NUMBER) -> NUMBER:
    mut p: NUMBER = 1
    mut i: NUMBER = 0
    repeat [bit] times:
        p = [p] * 2
        i += 1
    return [p]

# Return an empty `BitSet64` (`0`).
# @pure
# @return NUMBER Empty 63-bit bitset.
task bitset64_new() -> NUMBER:
    return 0

# Test whether `bit` (0..62) is set in `bs`.
# @pure
# @param  bs   NUMBER  BitSet64 value.
# @param  bit  NUMBER  Bit index.
# @return FLAG True if set.
#[allow(W014)]
task bitset64_contains(bs: NUMBER, bit: NUMBER) -> FLAG:
    if [bit] < 0 or [bit] > 51:
        return false
    mask: NUMBER = call pow2_63([bit])
    shifted: NUMBER = ([bs] - ([bs] % [mask])) / [mask]
    return ([shifted] % 2) == 1

# Set `bit` (0..51) in `bs` without Result wrapper.
# @pure
# @param  bs   NUMBER  BitSet64 value.
# @param  bit  NUMBER  Bit index (0..51).
# @return NUMBER Updated bitset.
task bitset64_set_raw(bs: NUMBER, bit: NUMBER) -> NUMBER:
    if [bit] < 0 or [bit] > 51:
        return [bs]
    if call bitset64_contains([bs], [bit]):
        return [bs]
    mask: NUMBER = call pow2_63([bit])
    return [bs] + [mask]

# Set `bit` (0..51) in `bs`.
# @pure
# @param  bs   NUMBER  BitSet64 value.
# @param  bit  NUMBER  Bit index (0..51).
# @return Result<NUMBER, ColErr> Updated bitset or OutOfBounds.
task bitset64_set(bs: NUMBER, bit: NUMBER) -> Result<NUMBER, ColErr>:
    if [bit] < 0 or [bit] > 51:
        return Err(ColErr.OutOfBounds)
    return Ok(call bitset64_set_raw([bs], [bit]))

# Unset `bit` (0..51) in `bs` without Result wrapper.
# @pure
# @param  bs   NUMBER  BitSet64 value.
# @param  bit  NUMBER  Bit index (0..51).
# @return NUMBER Updated bitset.
task bitset64_unset_raw(bs: NUMBER, bit: NUMBER) -> NUMBER:
    if [bit] < 0 or [bit] > 51:
        return [bs]
    if not call bitset64_contains([bs], [bit]):
        return [bs]
    mask: NUMBER = call pow2_63([bit])
    return [bs] - [mask]

# Unset `bit` (0..51) in `bs`.
# @pure
# @param  bs   NUMBER  BitSet64 value.
# @param  bit  NUMBER  Bit index (0..51).
# @return Result<NUMBER, ColErr> Updated bitset or OutOfBounds.
task bitset64_unset(bs: NUMBER, bit: NUMBER) -> Result<NUMBER, ColErr>:
    if [bit] < 0 or [bit] > 51:
        return Err(ColErr.OutOfBounds)
    return Ok(call bitset64_unset_raw([bs], [bit]))

# Toggle `bit` (0..51) in `bs` without Result wrapper.
# @pure
# @param  bs   NUMBER  BitSet64 value.
# @param  bit  NUMBER  Bit index (0..51).
# @return NUMBER Updated bitset.
task bitset64_toggle_raw(bs: NUMBER, bit: NUMBER) -> NUMBER:
    if [bit] < 0 or [bit] > 51:
        return [bs]
    mask: NUMBER = call pow2_63([bit])
    if call bitset64_contains([bs], [bit]):
        return [bs] - [mask]
    return [bs] + [mask]

# Toggle `bit` (0..51) in `bs`.
# @pure
# @param  bs   NUMBER  BitSet64 value.
# @param  bit  NUMBER  Bit index (0..51).
# @return Result<NUMBER, ColErr> Updated bitset or OutOfBounds.
task bitset64_toggle(bs: NUMBER, bit: NUMBER) -> Result<NUMBER, ColErr>:
    if [bit] < 0 or [bit] > 51:
        return Err(ColErr.OutOfBounds)
    return Ok(call bitset64_toggle_raw([bs], [bit]))

# Count set bits in `bs`.
# @pure
# @param  bs  NUMBER  BitSet64 value.
# @return NUMBER Population count.
#[allow(W014)]
task bitset64_count_ones(bs: NUMBER) -> NUMBER:
    mut x: NUMBER = [bs]
    mut cnt: NUMBER = 0
    repeat 63 times:
        if [x] <= 0 -> stop
        if ([x] % 2) == 1:
            cnt += 1
        x = ([x] - ([x] % 2)) / 2
    return [cnt]

# Return true if `bs` has no bits set.
# @pure
# @param  bs  NUMBER  BitSet64 value.
# @return FLAG True if empty.
#[allow(W014)]
task bitset64_is_empty(bs: NUMBER) -> FLAG:
    return [bs] == 0

# Compute bitwise union (`a | b`) of two `BitSet64` values.
# @pure
# @param  a  NUMBER  First bitset.
# @param  b  NUMBER  Second bitset.
# @return NUMBER Union bitset.
#[allow(W014)]
task bitset64_union(a: NUMBER, b: NUMBER) -> NUMBER:
    mut out: NUMBER = 0
    mut p: NUMBER = 1
    mut xa: NUMBER = [a]
    mut xb: NUMBER = [b]
    mut bit: NUMBER = 0
    repeat 63 times:
        if [xa] <= 0 and [xb] <= 0 -> stop
        ba: NUMBER = [xa] % 2
        bb: NUMBER = [xb] % 2
        if [ba] == 1 or [bb] == 1:
            out += [p]
        xa = ([xa] - [ba]) / 2
        xb = ([xb] - [bb]) / 2
        if [bit] < 62:
            p = [p] * 2
        bit += 1
    return [out]

# Compute bitwise intersection (`a & b`) of two `BitSet64` values.
# @pure
# @param  a  NUMBER  First bitset.
# @param  b  NUMBER  Second bitset.
# @return NUMBER Intersection bitset.
#[allow(W014)]
task bitset64_intersect(a: NUMBER, b: NUMBER) -> NUMBER:
    mut out: NUMBER = 0
    mut p: NUMBER = 1
    mut xa: NUMBER = [a]
    mut xb: NUMBER = [b]
    mut bit: NUMBER = 0
    repeat 63 times:
        if [xa] <= 0 or [xb] <= 0 -> stop
        ba: NUMBER = [xa] % 2
        bb: NUMBER = [xb] % 2
        if [ba] == 1 and [bb] == 1:
            out += [p]
        xa = ([xa] - [ba]) / 2
        xb = ([xb] - [bb]) / 2
        if [bit] < 62:
            p = [p] * 2
        bit += 1
    return [out]

# Compute bitwise difference (`a & ~b`) of two `BitSet64` values.
# @pure
# @param  a  NUMBER  First bitset.
# @param  b  NUMBER  Second bitset.
# @return NUMBER Difference bitset.
#[allow(W014)]
task bitset64_difference(a: NUMBER, b: NUMBER) -> NUMBER:
    mut out: NUMBER = 0
    mut p: NUMBER = 1
    mut xa: NUMBER = [a]
    mut xb: NUMBER = [b]
    mut bit: NUMBER = 0
    repeat 63 times:
        if [xa] <= 0 -> stop
        ba: NUMBER = [xa] % 2
        bb: NUMBER = [xb] % 2
        if [ba] == 1 and [bb] == 0:
            out += [p]
        xa = ([xa] - [ba]) / 2
        xb = ([xb] - [bb]) / 2
        if [bit] < 62:
            p = [p] * 2
        bit += 1
    return [out]

# -----------------------------------------------------------------------------
# 2. BitSet (Multi-Word Bit Array, 62 Bits per Word)
# -----------------------------------------------------------------------------

# Create a multi-word `BitSet` sized for at least `cap_bits` bits.
# @pure
# @param  cap_bits  NUMBER  Minimum bit capacity.
# @return LIST<NUMBER> Zero-initialized word list.
task bitset_new(cap_bits: NUMBER) -> LIST<NUMBER>:
    adj: NUMBER = [cap_bits] + 51
    rem: NUMBER = [adj] % 52
    mut nwords: NUMBER = ([adj] - [rem]) / 52
    if [nwords] < 1:
        nwords = 1
    mut out: LIST<NUMBER> = []
    repeat [nwords] times:
        add 0 to [out]
    return [out]

# Replace word at `idx` in `words` with `val`.
# @pure
# @param  words  LIST<NUMBER>  Word list.
# @param  idx    NUMBER        Word index.
# @param  val    NUMBER        New word value.
# @return LIST<NUMBER> Updated word list.
#[allow(W014)]
task words_replace(words: LIST<NUMBER>, idx: NUMBER, val: NUMBER) -> LIST<NUMBER>:
    n: NUMBER = count of [words]
    mut out: LIST<NUMBER> = []
    mut i: NUMBER = 0
    repeat [n] times:
        if [i] == [idx]:
            add [val] to [out]
        else:
            get [words][i] or 0 -> [cur]
            add [cur] to [out]
        i += 1
    return [out]

# Check whether `bit` is set in multi-word `bs`.
# @pure
# @param  bs   LIST<NUMBER>  BitSet word list.
# @param  bit  NUMBER        Bit index.
# @return FLAG True if set.
task bitset_contains(bs: LIST<NUMBER>, bit: NUMBER) -> FLAG:
    if [bit] < 0:
        return false
    rem: NUMBER = [bit] % 52
    widx: NUMBER = ([bit] - [rem]) / 52
    if [widx] >= count of [bs]:
        return false
    get [bs][widx] or 0 -> [w]
    return call bitset64_contains([w], [rem])

# Validate `bit` against `cap_bits` for `BitSet` mutations.
# @pure
# @param  bit       NUMBER  Bit index.
# @param  cap_bits  NUMBER  Bit capacity.
# @return Result<(), ColErr> Ok(()) or OutOfBounds.
task bitset_check_bit(bit: NUMBER, cap_bits: NUMBER) -> Result<(), ColErr>:
    if [bit] < 0 or [bit] >= [cap_bits]:
        return Err(ColErr.OutOfBounds)
    return Ok(())

# Set `bit` in multi-word `bs`.
# @pure
# @param  bs   LIST<NUMBER>  BitSet word list.
# @param  bit  NUMBER        Bit index.
# @return LIST<NUMBER> Updated BitSet.
task bitset_set(bs: LIST<NUMBER>, bit: NUMBER) -> LIST<NUMBER>:
    rem: NUMBER = [bit] % 52
    widx: NUMBER = ([bit] - [rem]) / 52
    if [bit] < 0 or [widx] >= count of [bs]:
        return [bs]
    get [bs][widx] or 0 -> [w]
    nw: NUMBER = call bitset64_set_raw([w], [rem])
    return call words_replace([bs], [widx], [nw])

# Unset `bit` in multi-word `bs`.
# @pure
# @param  bs   LIST<NUMBER>  BitSet word list.
# @param  bit  NUMBER        Bit index.
# @return LIST<NUMBER> Updated BitSet.
task bitset_unset(bs: LIST<NUMBER>, bit: NUMBER) -> LIST<NUMBER>:
    rem: NUMBER = [bit] % 52
    widx: NUMBER = ([bit] - [rem]) / 52
    if [bit] < 0 or [widx] >= count of [bs]:
        return [bs]
    get [bs][widx] or 0 -> [w]
    nw: NUMBER = call bitset64_unset_raw([w], [rem])
    return call words_replace([bs], [widx], [nw])

# Toggle `bit` in multi-word `bs`.
# @pure
# @param  bs   LIST<NUMBER>  BitSet word list.
# @param  bit  NUMBER        Bit index.
# @return LIST<NUMBER> Updated BitSet.
task bitset_toggle(bs: LIST<NUMBER>, bit: NUMBER) -> LIST<NUMBER>:
    rem: NUMBER = [bit] % 52
    widx: NUMBER = ([bit] - [rem]) / 52
    if [bit] < 0 or [widx] >= count of [bs]:
        return [bs]
    get [bs][widx] or 0 -> [w]
    nw: NUMBER = call bitset64_toggle_raw([w], [rem])
    return call words_replace([bs], [widx], [nw])

# Count total set bits across all words of `bs`.
# @pure
# @param  bs  LIST<NUMBER>  BitSet word list.
# @return NUMBER Total set bits.
task bitset_count_ones(bs: LIST<NUMBER>) -> NUMBER:
    mut total: NUMBER = 0
    each w in [bs]:
        total += call bitset64_count_ones([w])
    return [total]

# Return true if no bits are set in `bs`.
# @pure
# @param  bs  LIST<NUMBER>  BitSet word list.
# @return FLAG True if empty.
#[allow(W014)]
task bitset_is_empty(bs: LIST<NUMBER>) -> FLAG:
    return call bitset_count_ones([bs]) == 0

# Clear all bits in `bs` preserving word count.
# @pure
# @param  bs  LIST<NUMBER>  BitSet word list.
# @return LIST<NUMBER> Zeroed BitSet.
task bitset_clear(bs: LIST<NUMBER>) -> LIST<NUMBER>:
    mut out: LIST<NUMBER> = []
    each _w in [bs]:
        add 0 to [out]
    return [out]

# Compute word-wise union of two `BitSet` lists.
# @pure
# @param  a  LIST<NUMBER>  First BitSet.
# @param  b  LIST<NUMBER>  Second BitSet.
# @return LIST<NUMBER> Union BitSet.
task bitset_union_with(a: LIST<NUMBER>, b: LIST<NUMBER>) -> LIST<NUMBER>:
    na: NUMBER = count of [a]
    nb: NUMBER = count of [b]
    mut n: NUMBER = [na]
    if [nb] > [n]:
        n = [nb]
    mut out: LIST<NUMBER> = []
    mut i: NUMBER = 0
    repeat [n] times:
        get [a][i] or 0 -> [wa]
        get [b][i] or 0 -> [wb]
        add call bitset64_union([wa], [wb]) to [out]
        i += 1
    return [out]

# Compute word-wise intersection of two `BitSet` lists.
# @pure
# @param  a  LIST<NUMBER>  First BitSet.
# @param  b  LIST<NUMBER>  Second BitSet.
# @return LIST<NUMBER> Intersection BitSet.
task bitset_intersect_with(a: LIST<NUMBER>, b: LIST<NUMBER>) -> LIST<NUMBER>:
    na: NUMBER = count of [a]
    nb: NUMBER = count of [b]
    mut n: NUMBER = [na]
    if [nb] < [n]:
        n = [nb]
    mut out: LIST<NUMBER> = []
    mut i: NUMBER = 0
    repeat [n] times:
        get [a][i] or 0 -> [wa]
        get [b][i] or 0 -> [wb]
        add call bitset64_intersect([wa], [wb]) to [out]
        i += 1
    return [out]

# Compute word-wise difference (`a & ~b`) of two `BitSet` lists.
# @pure
# @param  a  LIST<NUMBER>  First BitSet.
# @param  b  LIST<NUMBER>  Second BitSet.
# @return LIST<NUMBER> Difference BitSet.
task bitset_difference_with(a: LIST<NUMBER>, b: LIST<NUMBER>) -> LIST<NUMBER>:
    na: NUMBER = count of [a]
    mut out: LIST<NUMBER> = []
    mut i: NUMBER = 0
    repeat [na] times:
        get [a][i] or 0 -> [wa]
        get [b][i] or 0 -> [wb]
        add call bitset64_difference([wa], [wb]) to [out]
        i += 1
    return [out]

# -----------------------------------------------------------------------------
# 3. RingBuf (Fixed-Capacity Circular Deque: [head, tail, len, cap, ...slots])
# -----------------------------------------------------------------------------

# Create a fixed-capacity `RingBuf` with capacity `cap`.
# @pure
# @param  cap  NUMBER  Maximum number of elements (>= 1).
# @return LIST<NUMBER> Initialized RingBuf state.
task ring_new(cap: NUMBER) -> LIST<NUMBER>:
    mut c: NUMBER = [cap]
    if [c] < 1:
        c = 1
    mut rb: LIST<NUMBER> = [0, 0, 0, [c]]
    repeat [c] times:
        add 0 to [rb]
    return [rb]

# Return current element count of `rb`.
# @pure
# @param  rb  LIST<NUMBER>  RingBuf state.
# @return NUMBER Element count.
task ring_len(rb: LIST<NUMBER>) -> NUMBER:
    get [rb][2] or 0 -> [n]
    return [n]

# Return fixed capacity of `rb`.
# @pure
# @param  rb  LIST<NUMBER>  RingBuf state.
# @return NUMBER Capacity.
task ring_capacity(rb: LIST<NUMBER>) -> NUMBER:
    get [rb][3] or 0 -> [c]
    return [c]

# Return true if `rb` is empty.
# @pure
# @param  rb  LIST<NUMBER>  RingBuf state.
# @return FLAG True if empty.
#[allow(W014)]
task ring_is_empty(rb: LIST<NUMBER>) -> FLAG:
    return call ring_len([rb]) == 0

# Return true if `rb` is full.
# @pure
# @param  rb  LIST<NUMBER>  RingBuf state.
# @return FLAG True if full.
#[allow(W014)]
task ring_is_full(rb: LIST<NUMBER>) -> FLAG:
    return call ring_len([rb]) >= call ring_capacity([rb])

# Validate that `rb` has space for one more item.
# @pure
# @param  rb  LIST<NUMBER>  RingBuf state.
# @return Result<(), ColErr> Ok(()) or CapacityExceeded.
task ring_check_push(rb: LIST<NUMBER>) -> Result<(), ColErr>:
    if call ring_is_full([rb]):
        return Err(ColErr.CapacityExceeded)
    return Ok(())

# Peek at the front element without removing it.
# @pure
# @param  rb  LIST<NUMBER>  RingBuf state.
# @return Result<NUMBER, ColErr> Front element or Empty.
task ring_peek_front(rb: LIST<NUMBER>) -> Result<NUMBER, ColErr>:
    if call ring_is_empty([rb]):
        return Err(ColErr.Empty)
    get [rb][0] or 0 -> [head]
    get [rb][4 + [head]] or 0 -> [val]
    return Ok([val])

# Peek at the back element without removing it.
# @pure
# @param  rb  LIST<NUMBER>  RingBuf state.
# @return Result<NUMBER, ColErr> Back element or Empty.
task ring_peek_back(rb: LIST<NUMBER>) -> Result<NUMBER, ColErr>:
    if call ring_is_empty([rb]):
        return Err(ColErr.Empty)
    get [rb][1] or 0 -> [tail]
    cap: NUMBER = call ring_capacity([rb])
    idx: NUMBER = ([tail] + [cap] - 1) % [cap]
    get [rb][4 + [idx]] or 0 -> [val]
    return Ok([val])

# Rebuild `RingBuf` updating header `[nh, nt, nlen]` and optional slot `[slot_idx] = val`.
# @pure
# @param  rb        LIST<NUMBER>  RingBuf state.
# @param  nh        NUMBER        New head.
# @param  nt        NUMBER        New tail.
# @param  nlen      NUMBER        New length.
# @param  slot_idx  NUMBER        Slot index to overwrite, or -1 for none.
# @param  val       NUMBER        Value to write when `slot_idx >= 0`.
# @return LIST<NUMBER> Updated RingBuf state.
#[allow(W014)]
task ring_rebuild(rb: LIST<NUMBER>, nh: NUMBER, nt: NUMBER, nlen: NUMBER, slot_idx: NUMBER, val: NUMBER) -> LIST<NUMBER>:
    cap: NUMBER = call ring_capacity([rb])
    mut out: LIST<NUMBER> = [[nh], [nt], [nlen], [cap]]
    mut i: NUMBER = 0
    repeat [cap] times:
        if [i] == [slot_idx]:
            add [val] to [out]
        else:
            get [rb][4 + [i]] or 0 -> [cur]
            add [cur] to [out]
        i += 1
    return [out]

# Push `val` to the back of `rb` (no-op if full; call `ring_check_push` to reject).
# @pure
# @param  rb   LIST<NUMBER>  RingBuf state.
# @param  val  NUMBER        Element to push.
# @return LIST<NUMBER> Updated RingBuf state.
task ring_push_back(rb: LIST<NUMBER>, val: NUMBER) -> LIST<NUMBER>:
    if call ring_is_full([rb]):
        return [rb]
    get [rb][0] or 0 -> [head]
    get [rb][1] or 0 -> [tail]
    len: NUMBER = call ring_len([rb])
    cap: NUMBER = call ring_capacity([rb])
    nt: NUMBER = ([tail] + 1) % [cap]
    return call ring_rebuild([rb], [head], [nt], [len] + 1, [tail], [val])

# Push `val` to the back of `rb`, overwriting the oldest element if full.
# @pure
# @param  rb   LIST<NUMBER>  RingBuf state.
# @param  val  NUMBER        Element to push.
# @return LIST<NUMBER> Updated RingBuf state.
task ring_push_back_overwrite(rb: LIST<NUMBER>, val: NUMBER) -> LIST<NUMBER>:
    if not call ring_is_full([rb]):
        return call ring_push_back([rb], [val])
    get [rb][0] or 0 -> [head]
    get [rb][1] or 0 -> [tail]
    cap: NUMBER = call ring_capacity([rb])
    nh: NUMBER = ([head] + 1) % [cap]
    nt: NUMBER = ([tail] + 1) % [cap]
    return call ring_rebuild([rb], [nh], [nt], [cap], [tail], [val])

# Push `val` to the front of `rb` (no-op if full).
# @pure
# @param  rb   LIST<NUMBER>  RingBuf state.
# @param  val  NUMBER        Element to push.
# @return LIST<NUMBER> Updated RingBuf state.
task ring_push_front(rb: LIST<NUMBER>, val: NUMBER) -> LIST<NUMBER>:
    if call ring_is_full([rb]):
        return [rb]
    get [rb][0] or 0 -> [head]
    get [rb][1] or 0 -> [tail]
    len: NUMBER = call ring_len([rb])
    cap: NUMBER = call ring_capacity([rb])
    nh: NUMBER = ([head] + [cap] - 1) % [cap]
    return call ring_rebuild([rb], [nh], [tail], [len] + 1, [nh], [val])

# Pop and return the front element value (use `ring_pop_front_rest` for updated buffer).
# @pure
# @param  rb  LIST<NUMBER>  RingBuf state.
# @return Result<NUMBER, ColErr> Popped front element or Empty.
task ring_pop_front_val(rb: LIST<NUMBER>) -> Result<NUMBER, ColErr>:
    return call ring_peek_front([rb])

# Return `RingBuf` after removing the front element.
# @pure
# @param  rb  LIST<NUMBER>  RingBuf state.
# @return LIST<NUMBER> Updated RingBuf state.
task ring_pop_front_rest(rb: LIST<NUMBER>) -> LIST<NUMBER>:
    if call ring_is_empty([rb]):
        return [rb]
    get [rb][0] or 0 -> [head]
    get [rb][1] or 0 -> [tail]
    len: NUMBER = call ring_len([rb])
    cap: NUMBER = call ring_capacity([rb])
    nh: NUMBER = ([head] + 1) % [cap]
    return call ring_rebuild([rb], [nh], [tail], [len] - 1, -1, 0)

# Pop and return the back element value.
# @pure
# @param  rb  LIST<NUMBER>  RingBuf state.
# @return Result<NUMBER, ColErr> Popped back element or Empty.
task ring_pop_back_val(rb: LIST<NUMBER>) -> Result<NUMBER, ColErr>:
    return call ring_peek_back([rb])

# Return `RingBuf` after removing the back element.
# @pure
# @param  rb  LIST<NUMBER>  RingBuf state.
# @return LIST<NUMBER> Updated RingBuf state.
task ring_pop_back_rest(rb: LIST<NUMBER>) -> LIST<NUMBER>:
    if call ring_is_empty([rb]):
        return [rb]
    get [rb][0] or 0 -> [head]
    get [rb][1] or 0 -> [tail]
    len: NUMBER = call ring_len([rb])
    cap: NUMBER = call ring_capacity([rb])
    nt: NUMBER = ([tail] + [cap] - 1) % [cap]
    return call ring_rebuild([rb], [head], [nt], [len] - 1, -1, 0)

# Clear all elements in `rb` without changing capacity.
# @pure
# @param  rb  LIST<NUMBER>  RingBuf state.
# @return LIST<NUMBER> Cleared RingBuf state.
task ring_clear(rb: LIST<NUMBER>) -> LIST<NUMBER>:
    return call ring_rebuild([rb], 0, 0, 0, -1, 0)

# -----------------------------------------------------------------------------
# 4. FixedHashMap (Fixed-Capacity Open-Addressing Map with Tombstones)
#    Layout: [cap_str, len_str, seed_str, slot_0, ..., slot_{cap-1}]
#    Slot markers: "\x01" = empty, "\x02" = tombstone, "key\x1fval" = occupied.
# -----------------------------------------------------------------------------

# Create a fixed-capacity open-addressing map with `cap` slots and hash `seed`.
# @pure
# @param  cap   NUMBER  Fixed slot capacity (>= 2).
# @param  seed  NUMBER  Hash seed for HashDoS resistance.
# @return LIST<TEXT> Initialized FixedHashMap.
task fmap_new(cap: NUMBER, seed: NUMBER) -> LIST<TEXT>:
    mut c: NUMBER = [cap]
    if [c] < 2:
        c = 2
    mut m: LIST<TEXT> = ["[c]", "0", "[seed]"]
    repeat [c] times:
        add "\x01" to [m]
    return [m]

# Parse integer field from `FixedHashMap` header slot.
# @pure
# @param  m    LIST<TEXT>  Map state.
# @param  idx  NUMBER      Header index (0=cap, 1=len, 2=seed).
# @return NUMBER Parsed integer.
task fmap_hdr(m: LIST<TEXT>, idx: NUMBER) -> NUMBER:
    get [m][idx] or "0" -> [s]
    to number [s] -> [n] or:
        return 0
    return [n]

# Return number of active entries in `FixedHashMap`.
# @pure
# @param  m  LIST<TEXT>  Map state.
# @return NUMBER Entry count.
task fmap_len(m: LIST<TEXT>) -> NUMBER:
    return call fmap_hdr([m], 1)

# Extract key part before `\x1f` from an occupied slot slice as zero-copy SLICE.
# @pure
# @param  sl  SLICE  Encoded `"key\x1fval"` slice.
# @return SLICE Key slice.
#[allow(W014)]
task slot_key(sl: SLICE) -> SLICE:
    n: NUMBER = count of [sl]
    mut i: NUMBER = 0
    repeat [n] times:
        if call byte_at([sl], [i]) == 31:
            return [sl][0..[i]]
        i += 1
    return [sl]

# Extract value part after `\x1f` from an occupied slot slice as zero-copy SLICE.
# @pure
# @param  sl  SLICE  Encoded `"key\x1fval"` slice.
# @return SLICE Value slice.
#[allow(W014)]
task slot_val(sl: SLICE) -> SLICE:
    n: NUMBER = count of [sl]
    mut i: NUMBER = 0
    repeat [n] times:
        if call byte_at([sl], [i]) == 31:
            return [sl][[i] + 1..]
        i += 1
    return [sl][[n]..]

# Check whether an occupied slot matches `key`.
# @pure
# @param  slot  TEXT   Slot string.
# @param  key   SLICE  Lookup key.
# @return FLAG True if slot is occupied and key matches.
task slot_matches_key(slot: TEXT, key: SLICE) -> FLAG:
    if [slot] is "\x01" or [slot] is "\x02":
        return false
    slot_sl: SLICE = [slot]
    sk_sl: SLICE = call slot_key([slot_sl])
    return call eq_slice([sk_sl], [key])

# Find slot index for `key` in `m` (`>= 0` if found, `-1` if absent).
# @pure
# @param  m    LIST<TEXT>  Map state.
# @param  key  SLICE       Lookup key.
# @return NUMBER Slot index (0..cap-1) or -1.
#[allow(W014)]
task fmap_find_slot(m: LIST<TEXT>, key: SLICE) -> NUMBER:
    cap: NUMBER = call fmap_hdr([m], 0)
    seed: NUMBER = call fmap_hdr([m], 2)
    h: NUMBER = call hash_bytes([key], [seed])
    mut idx: NUMBER = [h] % [cap]
    repeat [cap] times:
        get [m][3 + [idx]] or "\x01" -> [slot]
        if [slot] is "\x01":
            return -1
        if call slot_matches_key([slot], [key]):
            return [idx]
        idx = ([idx] + 1) % [cap]
    return -1

# Find insertion slot for `key` in `m` (`>= 0` if found/available, `-1` if table full).
# @pure
# @param  m    LIST<TEXT>  Map state.
# @param  key  SLICE       Key to insert.
# @return NUMBER Target slot index or -1.
#[allow(W014)]
task fmap_insert_slot(m: LIST<TEXT>, key: SLICE) -> NUMBER:
    cap: NUMBER = call fmap_hdr([m], 0)
    seed: NUMBER = call fmap_hdr([m], 2)
    h: NUMBER = call hash_bytes([key], [seed])
    mut idx: NUMBER = [h] % [cap]
    mut first_tomb: NUMBER = -1
    repeat [cap] times:
        get [m][3 + [idx]] or "\x01" -> [slot]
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

# Look up `key` in `FixedHashMap` without allocation.
# @pure
# @param  m    LIST<TEXT>  Map state.
# @param  key  SLICE       Lookup key.
# @return Result<SLICE, ColErr> Associated value slice or Empty.
task fmap_get(m: LIST<TEXT>, key: SLICE) -> Result<SLICE, ColErr>:
    idx: NUMBER = call fmap_find_slot([m], [key])
    if [idx] < 0:
        return Err(ColErr.Empty)
    get [m][3 + [idx]] or "" -> [slot]
    slot_sl: SLICE = [slot]
    return Ok(call slot_val([slot_sl]))

# Return true if `FixedHashMap` contains `key`.
# @pure
# @param  m    LIST<TEXT>  Map state.
# @param  key  SLICE       Lookup key.
# @return FLAG True if present.
task fmap_contains_key(m: LIST<TEXT>, key: SLICE) -> FLAG:
    return call fmap_find_slot([m], [key]) >= 0

# Rebuild `FixedHashMap` with updated length and slot at `target_idx`.
# @pure
# @param  m           LIST<TEXT>  Map state.
# @param  nlen        NUMBER      New entry count.
# @param  target_idx  NUMBER      Slot index to replace.
# @param  entry       TEXT        New slot string.
# @return LIST<TEXT> Updated FixedHashMap.
#[allow(W014)]
task fmap_rebuild(m: LIST<TEXT>, nlen: NUMBER, target_idx: NUMBER, entry: TEXT) -> LIST<TEXT>:
    cap: NUMBER = call fmap_hdr([m], 0)
    seed: NUMBER = call fmap_hdr([m], 2)
    mut out: LIST<TEXT> = ["[cap]", "[nlen]", "[seed]"]
    mut i: NUMBER = 0
    repeat [cap] times:
        if [i] == [target_idx]:
            add [entry] to [out]
        else:
            get [m][3 + [i]] or "\x01" -> [cur]
            add [cur] to [out]
        i += 1
    return [out]

# Check whether `key` can be inserted into `FixedHashMap`.
# @pure
# @param  m    LIST<TEXT>  Map state.
# @param  key  SLICE       Key to insert.
# @return Result<(), ColErr> Ok(()) or CapacityExceeded.
task fmap_check_insert(m: LIST<TEXT>, key: SLICE) -> Result<(), ColErr>:
    idx: NUMBER = call fmap_insert_slot([m], [key])
    if [idx] < 0:
        return Err(ColErr.CapacityExceeded)
    return Ok(())

# Insert or update `(key, val)` in `FixedHashMap`.
# @pure
# @param  m    LIST<TEXT>  Map state.
# @param  key  SLICE       Key slice.
# @param  val  SLICE       Value slice.
# @return LIST<TEXT> Updated FixedHashMap.
task fmap_insert(m: LIST<TEXT>, key: SLICE, val: SLICE) -> LIST<TEXT>:
    idx: NUMBER = call fmap_insert_slot([m], [key])
    if [idx] < 0:
        return [m]
    get [m][3 + [idx]] or "\x01" -> [cur]
    mut nlen: NUMBER = call fmap_len([m])
    if [cur] is "\x01" or [cur] is "\x02":
        nlen += 1
    return call fmap_rebuild([m], [nlen], [idx], "[key]\x1f[val]")

# Remove `key` from `FixedHashMap` using tombstone marker `"\x02"`.
# @pure
# @param  m    LIST<TEXT>  Map state.
# @param  key  SLICE       Key to remove.
# @return LIST<TEXT> Updated FixedHashMap.
task fmap_remove(m: LIST<TEXT>, key: SLICE) -> LIST<TEXT>:
    idx: NUMBER = call fmap_find_slot([m], [key])
    if [idx] < 0:
        return [m]
    nlen: NUMBER = call fmap_len([m]) - 1
    return call fmap_rebuild([m], [nlen], [idx], "\x02")

# Clear all entries in `FixedHashMap` preserving capacity and seed.
# @pure
# @param  m  LIST<TEXT>  Map state.
# @return LIST<TEXT> Empty FixedHashMap.
task fmap_clear(m: LIST<TEXT>) -> LIST<TEXT>:
    cap: NUMBER = call fmap_hdr([m], 0)
    seed: NUMBER = call fmap_hdr([m], 2)
    return call fmap_new([cap], [seed])
