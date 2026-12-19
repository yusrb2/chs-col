# lib/core.chs - Error Domain, Static Contracts, and Pure Hasher for chs-col

# Explicit collection error domain (1-byte uint8_t tag, 0 padding).
#[derive(Debug, Eq, Clone)]
enum ColErr:
    CapacityExceeded
    OutOfBounds
    Empty
    ArenaOutOfMemory
    DuplicateKey

# Three-way ordering result for Ord comparisons (1-byte uint8_t tag, 0 padding).
#[derive(Debug, Eq, Clone)]
enum Ordering:
    Less
    Equal
    Greater

# Static contract for hashable types (monomorphized, zero vtable).
contract Hash:
    hash

# Static contract for equality-comparable types (monomorphized, zero vtable).
contract Eq:
    eq

# Static contract for totally ordered types (monomorphized, zero vtable).
contract Ord:
    cmp

# Compute a 63-bit non-negative hash of `data` using FNV-1a with 8-byte unrolled loop
# and multiplicative finalizer, seeded to resist HashDoS.
# @pure
# @param  data  SLICE   Read-only byte slice to hash.
# @param  seed  NUMBER  64-bit hash seed.
# @return NUMBER Non-negative 63-bit hash value.
#[allow(W014)]
task hash_bytes(data: SLICE, seed: NUMBER) -> NUMBER:
    n: NUMBER = count of [data]
    mut h: NUMBER = call wrapping_add(2166136261, [seed])
    mut i: NUMBER = 0
    repeat [n] times:
        if [i] + 8 > [n] -> stop
        b0: NUMBER = call byte_at([data], [i])
        b1: NUMBER = call byte_at([data], [i] + 1)
        b2: NUMBER = call byte_at([data], [i] + 2)
        b3: NUMBER = call byte_at([data], [i] + 3)
        b4: NUMBER = call byte_at([data], [i] + 4)
        b5: NUMBER = call byte_at([data], [i] + 5)
        b6: NUMBER = call byte_at([data], [i] + 6)
        b7: NUMBER = call byte_at([data], [i] + 7)
        w0: NUMBER = [b0] + [b1] * 256 + [b2] * 65536 + [b3] * 16777216
        w1: NUMBER = [b4] + [b5] * 256 + [b6] * 65536 + [b7] * 16777216
        h = call wrapping_mul(call wrapping_add([h], [w0]), 16777619)
        h = call wrapping_mul(call wrapping_add([h], [w1]), 16777619)
        i += 8
    repeat [n] times:
        if [i] >= [n] -> stop
        b: NUMBER = call byte_at([data], [i])
        h = call wrapping_mul(call wrapping_add([h], [b]), 16777619)
        i += 1
    h = call wrapping_mul(call wrapping_add([h], [n]), 1099511628211)
    mut res: NUMBER = [h] % 2305843009213693951
    if [res] < 0:
        res = [res] + 2305843009213693951
    return [res]

# Hash a `TEXT` value with `seed` via zero-copy `SLICE` view.
# @pure
# @param  s     TEXT    Input string.
# @param  seed  NUMBER  Hash seed.
# @return NUMBER Non-negative hash value.
task hash_str(s: TEXT, seed: NUMBER) -> NUMBER:
    sl: SLICE = [s]
    return call hash_bytes([sl], [seed])

# Hash a `NUMBER` value with `seed` using SplitMix-style wrapping multiply.
# @pure
# @param  n     NUMBER  Input integer.
# @param  seed  NUMBER  Hash seed.
# @return NUMBER Non-negative hash value.
task hash_num(n: NUMBER, seed: NUMBER) -> NUMBER:
    h0: NUMBER = call wrapping_add([n], [seed])
    h1: NUMBER = call wrapping_mul(call wrapping_add([h0], 2654435761), 2246822519)
    mut res: NUMBER = [h1] % 2305843009213693951
    if [res] < 0:
        res = [res] + 2305843009213693951
    return [res]

# Hash a `FLAG` boolean value with `seed`.
# @pure
# @param  f     FLAG    Boolean value.
# @param  seed  NUMBER  Hash seed.
# @return NUMBER Non-negative hash value.
task hash_flag(f: FLAG, seed: NUMBER) -> NUMBER:
    if [f]:
        return call hash_num(1, [seed])
    return call hash_num(0, [seed])

# Default `Hash` contract implementation for `NUMBER`.
# @pure
# @param  x  NUMBER  Value to hash.
# @return NUMBER Non-negative hash value.
task hash(x: NUMBER) -> NUMBER:
    return call hash_num([x], 0)

# Compare two `NUMBER` values for equality.
# @pure
# @param  a  NUMBER  Left operand.
# @param  b  NUMBER  Right operand.
# @return FLAG True if equal.
#[allow(W014)]
task eq_num(a: NUMBER, b: NUMBER) -> FLAG:
    return [a] == [b]

# Compare two `TEXT` values for equality.
# @pure
# @param  a  TEXT  Left operand.
# @param  b  TEXT  Right operand.
# @return FLAG True if equal.
task eq_text(a: TEXT, b: TEXT) -> FLAG:
    return [a] is [b]

# Compare two `FLAG` values for equality.
# @pure
# @param  a  FLAG  Left operand.
# @param  b  FLAG  Right operand.
# @return FLAG True if equal.
task eq_flag(a: FLAG, b: FLAG) -> FLAG:
    return [a] is [b]

# Compare two `SLICE` values byte-for-byte without allocation.
# @pure
# @param  a  SLICE  Left slice.
# @param  b  SLICE  Right slice.
# @return FLAG True if byte-identical.
#[allow(W014)]
task eq_slice(a: SLICE, b: SLICE) -> FLAG:
    la: NUMBER = count of [a]
    lb: NUMBER = count of [b]
    if [la] != [lb]:
        return false
    mut i: NUMBER = 0
    repeat [la] times:
        ba: NUMBER = call byte_at([a], [i])
        bb: NUMBER = call byte_at([b], [i])
        if [ba] != [bb]:
            return false
        i += 1
    return true

# Default `Eq` contract implementation for `NUMBER`.
# @pure
# @param  a  NUMBER  Left operand.
# @return FLAG True if non-zero (unary contract adapter).
#[allow(W014)]
task eq(a: NUMBER) -> FLAG:
    return [a] != 0

# Compare two `NUMBER` values returning `Ordering`.
# @pure
# @param  a  NUMBER  Left operand.
# @param  b  NUMBER  Right operand.
# @return Ordering Less, Equal, or Greater.
#[allow(W014)]
task cmp_num(a: NUMBER, b: NUMBER) -> Ordering:
    if [a] < [b]:
        return Ordering.Less
    if [a] > [b]:
        return Ordering.Greater
    return Ordering.Equal

# Compare two `TEXT` values lexicographically by byte returning `Ordering`.
# @pure
# @param  a  TEXT  Left string.
# @param  b  TEXT  Right string.
# @return Ordering Less, Equal, or Greater.
#[allow(W014)]
task cmp_text(a: TEXT, b: TEXT) -> Ordering:
    sa: SLICE = [a]
    sb: SLICE = [b]
    la: NUMBER = count of [sa]
    lb: NUMBER = count of [sb]
    mut min_len: NUMBER = [la]
    if [lb] < [min_len]:
        min_len = [lb]
    mut i: NUMBER = 0
    repeat [min_len] times:
        ba: NUMBER = call byte_at([sa], [i])
        bb: NUMBER = call byte_at([sb], [i])
        if [ba] < [bb]:
            return Ordering.Less
        if [ba] > [bb]:
            return Ordering.Greater
        i += 1
    if [la] < [lb]:
        return Ordering.Less
    if [la] > [lb]:
        return Ordering.Greater
    return Ordering.Equal

# Default `Ord` contract implementation for `NUMBER` against 0.
# @pure
# @param  x  NUMBER  Value to order.
# @return Ordering Less, Equal, or Greater.
task cmp(x: NUMBER) -> Ordering:
    return call cmp_num([x], 0)

# Monomorphized generic hash helper bounded by `Hash` contract.
# @pure
# @param  item  T  Hashable item.
# @return NUMBER Hash value.
task contract_hash<T: Hash>(item: T) -> NUMBER:
    return call hash([item])

# Monomorphized generic equality helper bounded by `Eq` contract.
# @pure
# @param  item  T  Comparable item.
# @return FLAG Equality flag.
task contract_eq<T: Eq>(item: T) -> FLAG:
    return call eq([item])

# Monomorphized generic ordering helper bounded by `Ord` contract.
# @pure
# @param  item  T  Orderable item.
# @return Ordering Ordering variant.
task contract_cmp<T: Ord>(item: T) -> Ordering:
    return call cmp([item])
