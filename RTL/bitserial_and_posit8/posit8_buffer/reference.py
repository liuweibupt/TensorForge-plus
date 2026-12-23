"""Exact K=16 Posit(8,1) dot. Sign-magnitude inputs, ordinary Posit output."""

from bisect import bisect_left
from typing import Iterator, Tuple


def _positive(code: int) -> int:
    """Decode a positive word in units of minpos = 2**-12."""
    bits = f"{code:07b}"
    run = len(bits) - len(bits.lstrip(bits[0]))
    regime = run - 1 if bits[0] == "1" else -run
    payload = bits[run + 1:]
    exponent = int(payload[:1] or "0")
    fraction = payload[1:]
    return int("1" + fraction, 2) << (12 + 2 * regime + exponent - len(fraction))


# Entry 0x80 is never consumed. NaR propagates even when multiplied by zero.
_POS = (0,) + tuple(_positive(c) for c in range(1, 128))
_SERIAL = _POS + tuple(-v for v in _POS)
_LEVEL = tuple(v << 12 for v in _POS)  # accumulator units of 2**-24


def _encode(total: int) -> int:
    if not total:
        return 0
    magnitude = abs(total)
    upper = bisect_left(_LEVEL, magnitude)
    if upper == 128:
        code = 127
    elif upper == 1:
        code = 1  # clamp every nonzero underflow
    else:
        delta = 2 * magnitude - (_LEVEL[upper - 1] + _LEVEL[upper])
        code = upper - int(delta < 0 or (delta == 0 and upper % 2 == 1))
    return code if total > 0 else (-code) & 0xff


def dot(a: int, b: int) -> int:
    """Round once after 16 exact products. Element 0 occupies the low byte."""
    x, y = a.to_bytes(16, "little"), b.to_bytes(16, "little")
    if 0x80 in x or 0x80 in y:
        return 0x80
    return _encode(sum(_SERIAL[i] * _SERIAL[j] for i, j in zip(x, y)))


def directed() -> Iterator[Tuple[int, int]]:
    """320 pairs covering signed midpoints, adjacent sums and exceptional cases."""
    # Half of each adjacent level gives its exact arithmetic midpoint.
    for lo in range(1, 127):
        pair = lo | ((lo + 1) << 8)
        for sign in (0, 0x8080):
            yield pair | sign, 0x3030
            if lo in (1, 2, 63, 64, 125, 126):
                for tiny in (0x01, 0x81):
                    yield pair | sign | (tiny << 16), 0x013030

    for lane in range(16):
        nar = 0x80 << (8 * lane)
        yield nar, 0
        yield 0, nar

    maximum = int.from_bytes(bytes([0x7f]) * 16, "little")
    yield 0, 0
    yield maximum, maximum
    yield maximum, (1 << 128) - 1
    yield maximum, int.from_bytes(bytes([0x7f, 0xff]) * 8, "little")
    for sign in (0, 0x80):
        yield 1 | sign, 1  # minpos squared
        yield 0x7f | sign, 1  # maxpos times minpos = 1
        yield 0x7f | sign, 0x40
        # Cancel two maximal products and retain one exact low bit.
        yield 0xff7f | ((1 | sign) << 16), 0x017f7f
