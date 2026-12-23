#!/usr/bin/env python3
"""Check both registered encoder implementations against a decoded-value oracle."""
import argparse
from bisect import bisect_left
import csv
from fractions import Fraction
import hashlib
from pathlib import Path
import random
import subprocess
import tempfile

HERE = Path(__file__).resolve().parent


def positive_posit(code):
    if not code:
        return Fraction(0)
    bits = f"{code:07b}"
    run = len(bits) - len(bits.lstrip(bits[0]))
    k = run - 1 if bits[0] == "1" else -run
    suffix = bits[run + 1:]
    exponent = int(suffix[:1] or "0")
    frac = suffix[1:]
    return Fraction(2)**(2*k + exponent) * Fraction(int("1" + frac, 2), 2**len(frac))


def positive_float(code):
    exponent, frac = divmod(code, 8)
    return Fraction(frac, 512) if exponent == 0 else Fraction(8+frac, 8) * Fraction(2)**(exponent-7)


POSIT = tuple(map(positive_posit, range(128)))
# The virtual next normal at 256 gives the FP overflow midpoint at 248.
FLOAT = tuple(map(positive_float, range(120))) + (Fraction(256),)


def reference(mode, sign, scale, sig, zero, special):
    if mode == 3 or (special and mode == 2):
        return 0x100  # error + zero payload
    if special:
        return (0x80, 0x7c)[mode]
    if zero:
        return 0x80 if sign and mode == 1 else 0
    value = Fraction(sig, 32768) * Fraction(2)**scale
    if mode == 2:
        return min(127, max(-128, round(-value if sign else value))) & 255
    grid = POSIT if mode == 0 else FLOAT
    lo = 1 if mode == 0 else 0
    hi = min(len(grid)-1, bisect_left(grid, value, lo=lo))
    code = min({hi, max(lo, hi-1)}, key=lambda i: (abs(grid[i]-value), i % 2))
    return (-code if mode == 0 else 128 | code) & 255 if sign else code


def canonical(value):
    scale = value.numerator.bit_length() - value.denominator.bit_length()
    if value < Fraction(2)**scale:
        scale -= 1
    sig = value * Fraction(2)**(15-scale)
    assert int(sig) == sig and 32768 <= sig <= 65535
    return scale, int(sig)


def vectors():
    rng = random.Random(20261201)
    for mode, grid in enumerate((POSIT, FLOAT, tuple(map(Fraction, range(130))))):
        points = {(scale, sig) for scale in (-512, -128, 127, 511) for sig in (32768, 65535)}
        # All exact finite levels and both sides of every rounding boundary.
        for value in list(grid[1:]) + [(a+b)/2 for a, b in zip(grid, grid[1:])]:
            scale, sig = canonical(value)
            points.update((scale, s) for s in (sig-1, sig, sig+1) if 32768 <= s <= 65535)
            if sig == 32768:
                points.add((scale-1, 65535))
        for _ in range(2200):
            points.add((rng.randint(-16, 16), rng.randint(32768, 65535)))
        for scale, sig in sorted(points):
            for sign in (0, 1):
                yield mode, sign, scale, sig, 0, 0
    for mode in range(4):
        for sign in (0, 1):
            for zero, special in ((1, 0), (0, 1), (1, 1)):
                yield mode, sign, 0, 0, zero, special
    yield 3, 1, -4, 54321, 0, 0


def simulate(work):
    rows = []
    digest = [hashlib.sha256() for _ in range(4)]
    counts = [0]*4
    previous = 0
    with (work / "vectors.txt").open("w") as stream:
        def cycle(reset, valid, fields):
            nonlocal previous
            mode, sign, scale, sig, zero, special = fields
            if reset:
                previous = 0
            elif valid:
                previous = reference(*fields)
            data = f"{reset} {valid} {mode} {sign} {scale} {sig} {zero} {special} {previous}\n"
            stream.write(data)
            if valid and not reset:
                digest[mode].update(data.encode("ascii"))
                counts[mode] += 1
        cycle(1, 1, (0, 0, 0, 32768, 0, 0))
        samples = list(vectors())
        random.Random(1410).shuffle(samples)
        for i, fields in enumerate(samples):
            if i % 97 == 0:
                cycle(0, 0, fields)
            if i % 1031 == 1029:
                cycle(1, 1, fields)
            cycle(0, 1, fields)
    subprocess.run(["iverilog", "-g2012", "-s", "tb", "-o", work/"sim", HERE/"encoders.sv", HERE/"tb.sv"], check=True)
    log = subprocess.run(["vvp", "-N", work/"sim"], cwd=work, text=True, capture_output=True)
    if log.returncode or f"PASS {sum(counts)}" not in log.stdout.splitlines():
        raise RuntimeError(log.stdout + log.stderr)
    for mode, name in enumerate(("Posit8_es1", "FP8_E4M3", "INT8", "illegal_mode")):
        rows.append(dict(format=name, accepted_vectors=counts[mode], rtl_variants_checked=2,
                         ordered_oracle_sha256=digest[mode].hexdigest()))
    return rows


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, required=True)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory() as tmp:
        rows = simulate(Path(tmp))
    with args.output.open("w", newline="") as stream:
        writer = csv.DictWriter(stream, rows[0], lineterminator="\n")
        writer.writeheader()
        writer.writerows(rows)


if __name__ == "__main__":
    main()
