# lib/col.chs - Zero-Bloat Generic & Arena-First Collections for Chant

import "./core.chs"
import "./stack.chs"
import "./arena.chs"

# -----------------------------------------------------------------------------
# Inline Unit & Integration Tests
# -----------------------------------------------------------------------------

test "core: Hash, Eq, Ord contracts and 8-byte unrolled hash_bytes":
    assert call contract_hash(42) >= 0
    assert call contract_eq(1) is true
    assert call contract_eq(0) is false
    assert call contract_cmp(5) is Ordering.Greater
    assert call contract_cmp(0) is Ordering.Equal
    assert call contract_cmp(-3) is Ordering.Less
    h1: NUMBER = call hash_bytes("hello-world-12345678", 111)
    h2: NUMBER = call hash_bytes("hello-world-12345678", 222)
    assert [h1] >= 0
    assert [h2] >= 0
    assert [h1] < [h2] or [h1] > [h2]

test "ArenaVec: push across multiple resizes, extend_slice, swap_remove, pop empty":
    a: NUMBER = 0
    mut v: LIST<NUMBER> = call avec_with_capacity([a], 4)
    assert call avec_capacity([v]) is 4
    mut i: NUMBER = 0
    repeat 10 times:
        v = call avec_push([a], [v], [i] * 10)
        i += 1
    assert call avec_len([v]) is 10
    assert call avec_capacity([v]) is 16
    extra: LIST<NUMBER> = [100, 200]
    v = call avec_extend_slice([a], [v], [extra])
    assert call avec_len([v]) is 12
    v = call avec_swap_remove([v], 1)
    assert call avec_len([v]) is 11
    g1: call avec_get([v], 1)
    assert [g1].is_ok()
    get [v][2 + 1] or -1 -> [v1]
    assert [v1] is 200
    mut empty_v: LIST<NUMBER> = call avec_with_capacity([a], 4)
    assert not call avec_pop_val([empty_v]).is_ok()
    empty_v = call avec_pop_rest([empty_v])
    assert call avec_is_empty([empty_v]) is true

test "RingBuf: wrap-around cycles, push_front/pop_back, CapacityExceeded, overwrite":
    mut rb: LIST<NUMBER> = call ring_new(4)
    assert call ring_is_empty([rb]) is true
    rb = call ring_push_back([rb], 10)
    rb = call ring_push_back([rb], 20)
    rb = call ring_push_back([rb], 30)
    rb = call ring_push_back([rb], 40)
    assert call ring_is_full([rb]) is true
    assert not call ring_check_push([rb]).is_ok()
    # Overwrite oldest (10) with 50 -> [20, 30, 40, 50]
    rb = call ring_push_back_overwrite([rb], 50)
    pf: call ring_pop_front_val([rb])
    assert [pf].is_ok()
    rb = call ring_pop_front_rest([rb])
    pb: call ring_pop_back_val([rb])
    assert [pb].is_ok()
    rb = call ring_pop_back_rest([rb])
    # Wrap-around push_front + push_back
    rb = call ring_push_front([rb], 15)
    rb = call ring_push_back([rb], 45)
    assert call ring_len([rb]) is 4
    pkf: call ring_peek_front([rb])
    pkb: call ring_peek_back([rb])
    assert [pkf].is_ok()
    assert [pkb].is_ok()

test "SmallVec: inline <= N stays unspilled, spills to Arena on N + 1":
    a: NUMBER = 0
    mut sv: LIST<NUMBER> = call svec_new(4)
    sv = call svec_push([a], [sv], 1)
    sv = call svec_push([a], [sv], 2)
    sv = call svec_push([a], [sv], 3)
    sv = call svec_push([a], [sv], 4)
    assert call svec_len([sv]) is 4
    assert call svec_is_spilled([sv]) is false
    sv = call svec_push([a], [sv], 5)
    assert call svec_len([sv]) is 5
    assert call svec_is_spilled([sv]) is true
    g0: call svec_get([sv], 0)
    g4: call svec_get([sv], 4)
    assert [g0].is_ok()
    assert [g4].is_ok()
    get [sv][4 + 0] or -1 -> [sv0]
    get [sv][4 + 4] or -1 -> [sv4]
    assert [sv0] is 1
    assert [sv4] is 5

test "HashMap & FixedHashMap: collision, insert/remove/insert, auto-rehash, missing key":
    mut fm: LIST<TEXT> = call fmap_new(4, 42)
    fm = call fmap_insert([fm], "k1", "v1")
    fm = call fmap_insert([fm], "k2", "v2")
    fm = call fmap_insert([fm], "k3", "v3")
    fm = call fmap_insert([fm], "k4", "v4")
    assert not call fmap_check_insert([fm], "k5").is_ok()
    fm = call fmap_remove([fm], "k2")
    assert call fmap_contains_key([fm], "k2") is false
    fm = call fmap_insert([fm], "k5", "v5")
    gf: call fmap_get([fm], "k5")
    assert [gf].is_ok()
    assert not call fmap_get([fm], "missing").is_ok()
    a: NUMBER = 0
    mut hm: LIST<TEXT> = call hmap_with_seed([a], 4, 777)
    hm = call hmap_insert([a], [hm], "alpha", "1")
    hm = call hmap_insert([a], [hm], "beta", "2")
    hm = call hmap_insert([a], [hm], "gamma", "3")
    hm = call hmap_insert([a], [hm], "delta", "4")
    assert call hmap_capacity([hm]) >= 8
    hm = call hmap_remove([hm], "beta")
    hm = call hmap_insert([a], [hm], "epsilon", "5")
    assert call hmap_len([hm]) is 4
    g_eps: call hmap_get([hm], "epsilon")
    assert [g_eps].is_ok()
    assert not call hmap_get([hm], "beta").is_ok()

test "HashSet & BitSet / BitSet64: set algebra and boundary bits":
    mut b64_a: NUMBER = call bitset64_new()
    b64_a = call bitset64_set_raw([b64_a], 0)
    b64_a = call bitset64_set_raw([b64_a], 51)
    assert call bitset64_contains([b64_a], 0) is true
    assert call bitset64_contains([b64_a], 51) is true
    assert call bitset64_count_ones([b64_a]) is 2
    assert not call bitset64_set([b64_a], 52).is_ok()
    mut bsa: LIST<NUMBER> = call bitset_new(130)
    bsa = call bitset_set([bsa], 0)
    bsa = call bitset_set([bsa], 63)
    bsa = call bitset_set([bsa], 64)
    bsa = call bitset_set([bsa], 129)
    mut bsb: LIST<NUMBER> = call bitset_new(130)
    bsb = call bitset_set([bsb], 64)
    bsb = call bitset_set([bsb], 100)
    u: LIST<NUMBER> = call bitset_union_with([bsa], [bsb])
    inter: LIST<NUMBER> = call bitset_intersect_with([bsa], [bsb])
    diff: LIST<NUMBER> = call bitset_difference_with([bsa], [bsb])
    assert call bitset_count_ones([u]) is 5
    assert call bitset_count_ones([inter]) is 1
    assert call bitset_count_ones([diff]) is 3
    a: NUMBER = 0
    mut hs: LIST<TEXT> = call hset_with_capacity([a], 8)
    hs = call hset_insert([a], [hs], "one")
    hs = call hset_insert([a], [hs], "two")
    hs = call hset_insert([a], [hs], "one")
    assert call hset_len([hs]) is 2
    assert call hset_contains([hs], "two") is true
    hs = call hset_remove([hs], "two")
    assert call hset_contains([hs], "two") is false

test "BinaryHeap: sorted extraction on unsorted and duplicate elements":
    a: NUMBER = 0
    mut h: LIST<NUMBER> = call heap_new([a], 8)
    h = call heap_push([a], [h], 15)
    h = call heap_push([a], [h], 42)
    h = call heap_push([a], [h], 7)
    h = call heap_push([a], [h], 42)
    h = call heap_push([a], [h], 23)
    get [h][2] or -1 -> [top1]
    assert [top1] is 42
    h = call heap_pop_rest([h])
    get [h][2] or -1 -> [top2]
    assert [top2] is 42
    h = call heap_pop_rest([h])
    get [h][2] or -1 -> [top3]
    assert [top3] is 23
    h = call heap_pop_rest([h])
    get [h][2] or -1 -> [top4]
    assert [top4] is 15
    mut mh: LIST<NUMBER> = call heap_new([a], 4)
    mh = call min_heap_push([a], [mh], 30)
    mh = call min_heap_push([a], [mh], 10)
    mp: call min_heap_peek([mh])
    assert [mp].is_ok()

# -----------------------------------------------------------------------------
# Micro-Benchmarks
# -----------------------------------------------------------------------------

bench "BitSet64 set + contains (0 alloc)":
    bs0: NUMBER = call bitset64_new()
    v1: NUMBER = call bitset64_set_raw([bs0], 17)
    ok: FLAG = call bitset64_contains([v1], 17)
    _sink: black_box([ok])

bench "hash_bytes 32-byte slice (0 alloc)":
    h: NUMBER = call hash_bytes("0123456789abcdef0123456789abcdef", 12345)
    _sink: black_box([h])

bench "RingBuf peek_front + len (0 alloc)":
    rb: LIST<NUMBER> = [0, 2, 2, 4, 11, 22, 0, 0]
    pk: call ring_peek_front([rb])
    _sink: black_box([pk])

bench "SmallVec inline get (0 alloc)":
    sv: LIST<NUMBER> = [4, 4, 3, 0, 10, 20, 30, 0]
    g: call svec_get([sv], 2)
    _sink: black_box([g])

bench "HashMap hmap_get lookup (0 alloc)":
    hm: LIST<TEXT> = ["4", "2", "0", "987654321", "\x01", "alpha\x1f1", "\x01", "beta\x1f2"]
    res: call hmap_get([hm], "alpha")
    _sink: black_box([res])

bench "HashMap insert + ArenaVec push (arena_trim)":
    a: NUMBER = 0
    mut v: LIST<NUMBER> = call avec_with_capacity([a], 4)
    v = call avec_push([a], [v], 10)
    v = call avec_push([a], [v], 20)
    mut hm: LIST<TEXT> = call hmap_with_capacity([a], 4)
    hm = call hmap_insert([a], [hm], "k1", "v1")
    call arena_trim()
    _sink: black_box([hm])
