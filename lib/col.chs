# lib/col.chs - Zero-Bloat Generic & Arena-First Collections for Chant

import "./core.chs"
import "./stack.chs"
import "./arena.chs"
import "./algo.chs"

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

test "v0.2 Entry API: get_or_insert and word-count entry_inc with rehash":
    mut fm: LIST<TEXT> = call fmap_new(4, 99)
    fm = call fmap_get_or_insert([fm], "host", "localhost")
    fm = call fmap_get_or_insert([fm], "host", "ignored")
    gh: call fmap_get([fm], "host")
    assert [gh].is_ok()
    fm = call fmap_entry_inc([fm], "hits", 1)
    fm = call fmap_entry_inc([fm], "hits", 4)
    hits_r: call fmap_get([fm], "hits")
    assert [hits_r].is_ok()
    a: NUMBER = 0
    mut hm: LIST<TEXT> = call hmap_with_seed([a], 4, 31337)
    hm = call hmap_entry_inc([a], [hm], "w1", 2)
    hm = call hmap_entry_inc([a], [hm], "w2", 1)
    hm = call hmap_entry_inc([a], [hm], "w3", 1)
    hm = call hmap_entry_inc([a], [hm], "w1", 3)
    hm = call hmap_get_or_insert([a], [hm], "w4", "init")
    assert call hmap_capacity([hm]) >= 8
    assert call hmap_len([hm]) is 4

test "v0.2 SlotMap: generational ABA protection, reuse, and iter":
    a: NUMBER = 0
    mut sm: LIST<NUMBER> = call smap_with_capacity([a], 4)
    k1: NUMBER = call smap_next_key([sm])
    sm = call smap_insert([a], [sm], 100)
    k2: NUMBER = call smap_next_key([sm])
    sm = call smap_insert([a], [sm], 200)
    assert call smap_len([sm]) is 2
    g1: call smap_get([sm], [k1])
    assert [g1].is_ok()
    sm = call smap_set([sm], [k1], 150)
    sm = call smap_remove([sm], [k1])
    assert not call smap_get([sm], [k1]).is_ok()
    k1_reused: NUMBER = call smap_next_key([sm])
    sm = call smap_insert([a], [sm], 300)
    idx_reused: NUMBER = call slot_key_idx([k1_reused])
    idx_orig: NUMBER = call slot_key_idx([k1])
    assert ([idx_reused] - [idx_orig]) < 0.001 and ([idx_orig] - [idx_reused]) < 0.001
    assert not call smap_get([sm], [k1]).is_ok()
    assert call smap_get([sm], [k1_reused]).is_ok()
    assert call smap_get([sm], [k2]).is_ok()
    vals: LIST<NUMBER> = call smap_iter_vals([sm])
    assert count of [vals] is 2

test "v0.2 IndexMap: insertion order, in-place update, swap_remove vs shift_remove":
    a: NUMBER = 0
    mut im: LIST<TEXT> = call imap_with_capacity([a], 4)
    im = call imap_insert([a], [im], "first", "1")
    im = call imap_insert([a], [im], "second", "2")
    im = call imap_insert([a], [im], "third", "3")
    im = call imap_insert([a], [im], "fourth", "4")
    im = call imap_insert([a], [im], "second", "22")
    e1: call imap_get_index([im], 1)
    assert [e1].is_ok()
    assert call imap_get([im], "second").is_ok()
    im_shift: LIST<TEXT> = call imap_shift_remove([im], "second")
    assert call imap_len([im_shift]) is 3
    assert not call imap_contains_key([im_shift], "second")
    assert call imap_get([im_shift], "third").is_ok()
    im_swap: LIST<TEXT> = call imap_swap_remove([im], "first")
    assert call imap_len([im_swap]) is 3
    assert call imap_get([im_swap], "fourth").is_ok()

test "v0.2 LruCache: eviction, MRU touch, peek non-mutating, remove head/mid/tail":
    mut c: LIST<TEXT> = call lru_new(3)
    c = call lru_put([c], "a", "1")
    c = call lru_put([c], "b", "2")
    c = call lru_put([c], "c", "3")
    assert call lru_len([c]) is 3
    # Peek "a" does NOT promote it; "a" remains LRU tail
    assert call lru_peek([c], "a").is_ok()
    ev1: call lru_evicted_key([c], "d")
    assert [ev1].is_ok()
    # Touch "a" -> promotes "a" to MRU head, making "b" the LRU tail
    c = call lru_get_touch([c], "a")
    c = call lru_put([c], "d", "4")
    assert not call lru_contains_key([c], "b")
    assert call lru_contains_key([c], "a")
    # Remove head ("d"), tail ("c"), and remaining ("a")
    c = call lru_remove([c], "d")
    c = call lru_remove([c], "c")
    assert call lru_len([c]) is 1
    c = call lru_remove([c], "a")
    assert call lru_is_empty([c]) is true

test "v0.2 Algo: Introsort, binary_search, bounds, and dedup":
    empty_l: LIST<NUMBER> = []
    assert call is_sorted_num(call sort_unstable_num([empty_l])) is true
    one_l: LIST<NUMBER> = [7]
    assert call is_sorted_num(call sort_unstable_num([one_l])) is true
    rev_l: LIST<NUMBER> = [9, 8, 7, 6, 5, 4, 3, 2, 1, 0]
    s_rev: LIST<NUMBER> = call sort_unstable_num([rev_l])
    assert call is_sorted_num([s_rev]) is true
    eq_l: LIST<NUMBER> = [5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5]
    s_eq: LIST<NUMBER> = call sort_unstable_num([eq_l])
    assert call is_sorted_num([s_eq]) is true
    d_eq: LIST<NUMBER> = call dedup_num([s_eq])
    assert count of [d_eq] is 1
    # 24-element unsorted list triggers median-of-three quicksort + insertion sort
    unsorted: LIST<NUMBER> = [24, 3, 19, 7, 7, 1, 42, 15, 0, 11, 8, 33, 2, 19, 5, 13, 21, 34, 4, 9, 12, 6, 18, 10]
    sorted: LIST<NUMBER> = call sort_unstable_num([unsorted])
    assert call is_sorted_num([sorted]) is true
    bs_ok: call binary_search_num([sorted], 19)
    assert [bs_ok].is_ok()
    bs_miss: call binary_search_num([sorted], 14)
    assert not [bs_miss].is_ok()
    # Zero-alloc SLICE binary search ("abdfg")
    assert call is_sorted_bytes("abdfg") is true
    assert call binary_search_bytes("abdfg", 100).is_ok()
    assert not call binary_search_bytes("abdfg", 99).is_ok()

bench "v0.2 LruCache peek (0 alloc)":
    c: LIST<TEXT> = ["3", "2", "1", "0", "a", "1", "-1", "1", "b", "2", "0", "-1", "\x01", "", "-1", "-1"]
    r: call lru_peek([c], "b")
    _sink: black_box([r])

bench "v0.2 binary_search_bytes (0 alloc)":
    r: call binary_search_bytes("0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz", 90)
    _sink: black_box([r])

bench "v0.2 is_sorted_bytes (0 alloc)":
    ok: FLAG = call is_sorted_bytes("0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz")
    _sink: black_box([ok])

bench "v0.2 SlotMap smap_get (0 alloc)":
    sm: LIST<NUMBER> = [4, 2, 2, 1, 1, 100, 1, 1, 200, 0, 1, 3, 0, 1, -1]
    k: NUMBER = 1048577
    r: call smap_get([sm], [k])
    _sink: black_box([r])

bench "v0.2 IndexMap imap_get":
    im: LIST<TEXT> = ["4", "2", "0", "987654321", "-1", "0", "-1", "1", "first\x1f1", "second\x1f2"]
    r: call imap_get([im], "second")
    _sink: black_box([r])

bench "v0.2 Introsort 24 elements":
    xs: LIST<NUMBER> = [24, 3, 19, 7, 7, 1, 42, 15, 0, 11, 8, 33, 2, 19, 5, 13, 21, 34, 4, 9, 12, 6, 18, 10]
    s: LIST<NUMBER> = call sort_unstable_num([xs])
    call arena_trim()
    _sink: black_box([s])
