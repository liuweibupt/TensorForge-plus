"""Cross-check the integer Posit oracle with an ordered rational codebook."""

from fractions import Fraction
from functools import lru_cache
import random

from reference import directed, dot


def _codebook():
    # Enumerate representable values by increasing regime and significand.
    yield Fraction(0)
    for k in range(-6, 7):
        regime_bits = -k + 1 if k < 0 else k + 2
        available = max(0, 7 - regime_bits)
        fractions = 1 << max(0, available - 1)
        for e in range(2 if available else 1):
            base = Fraction(4) ** k * 2**e
            for sig in range(fractions, 2 * fractions):
                yield base * Fraction(sig, fractions)


POS = tuple(_codebook())
INPUTS = POS + (None,) + tuple(-v for v in POS[1:])


@lru_cache(maxsize=8192)
def _nearest(x):
    if x == 0:
        return 0
    # Exhaustive minimum distance, with even codes first on ties.
    return min(range(1, 128), key=lambda i: (abs(POS[i] - x), i % 2))


def _rational_dot(a, b):
    total = Fraction(0)
    for lane in range(16):
        x = INPUTS[(a >> (8 * lane)) & 255]
        y = INPUTS[(b >> (8 * lane)) & 255]
        if x is None or y is None:
            return 0x80
        total += x * y
    result = _nearest(abs(total))
    return result if total >= 0 else 256 - result


def test_single_products():
    assert len(POS) == 128
    assert POS[1] == Fraction(1, 4096) and POS[-1] == 4096
    assert POS[0x30] == Fraction(1, 2) and POS[0x40] == 1
    for a in range(256):
        for b in range(256):
            if a == 0x80 or b == 0x80:
                expected = 0x80
            else:
                product = INPUTS[a] * INPUTS[b]
                expected = _nearest(abs(product))
                if product < 0:
                    expected = 256 - expected
            assert dot(a, b) == expected, (a, b)


def test_directed():
    pairs = list(directed())
    assert len(pairs) == len(set(pairs)) == 320
    for a, b in pairs:
        assert dot(a, b) == _rational_dot(a, b), (a, b)


def test_random_dots():
    rng = random.Random(20261212)
    for _ in range(512):
        a, b = rng.getrandbits(128), rng.getrandbits(128)
        assert dot(a, b) == _rational_dot(a, b), (a, b)
