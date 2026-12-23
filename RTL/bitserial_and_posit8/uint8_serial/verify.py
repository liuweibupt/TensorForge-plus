#!/usr/bin/env python3
"""Verify all K=16 unsigned SerialDot configurations against full-width Python sums."""
import argparse
from collections import deque
import csv
from fractions import Fraction
from pathlib import Path
import random
import subprocess
import tempfile

HERE = Path(__file__).resolve().parent
FULL, RANDOM, TIMEOUT = 512, 1024, 32768
MASK = 2**32 - 1
SEED = 20261212


def stimuli():
    # Boundaries, exact wraparound, and each element/bit in isolation.
    ones = (1 << 128) - 1
    yield 0, ones, MASK
    yield ones, 0, 0
    for carry in (0, MASK, 2**32 - 16*255**2, MASK - 16*255**2):
        yield ones, ones, carry
    for lane in range(16):
        for bit in range(8):
            yield 255 << (lane*8), 1 << (lane*8+bit), MASK
            yield 1 << (lane*8+bit), 255 << (lane*8), 0
    rng = random.Random(SEED)
    while True:
        yield rng.getrandbits(128), rng.getrandbits(128), rng.getrandbits(32)


def expected(a, b, c):
    return (c + sum(x*y for x, y in zip(a.to_bytes(16, 'little'),
                                        b.to_bytes(16, 'little')))) & MASK


def check(trace, answers, q, lanes, parallel):
    latency = 8 // q
    pending = deque()
    blocked = None
    phase = 'reset'
    completed = discarded = stalls = gaps = cycle = service = 0
    for line in trace.splitlines():
        if line in ('saturated', 'random', 'drained'):
            if pending or blocked is not None:
                raise ValueError(f'{phase}: undrained transactions')
            phase, cycle = line, 0
            continue
        if not line.startswith('edge '):
            continue
        _, index, signals, data = line.split()
        index = int(index)
        context = f'{phase} cycle {cycle}, input {index}'
        if signals[0] == '1':
            if signals[2] != '0':
                raise ValueError(f'{context}: accepted input during reset')
            discarded += len(pending)
            pending.clear()
            blocked = None
            continue
        if any(x not in '01' for x in signals):
            raise ValueError(f'{context}: unknown handshake {signals}')
        _, valid, ready, offered, sink = map(int, signals)
        accept = valid and ready
        if phase == 'saturated':
            # Every group admits L consecutive words in C clock edges.
            issue = cycle < FULL//lanes*latency and cycle % latency < lanes
            due = cycle >= latency and cycle % latency < lanes
            if accept != issue or offered != due:
                raise ValueError(f'{context}: expected issue/result {issue}/{due}, got {signals}')
        elif phase == 'random':
            stalls += offered and not sink
            gaps += not valid and index < FULL + RANDOM
        if blocked is not None and (not offered or data != blocked):
            raise ValueError(f'{context}: result changed under backpressure')
        blocked = data if offered and not sink else None
        # An output stall freezes every context. Measure latency in
        # advancing edges, independent of the round-robin implementation.
        if offered != bool(pending and pending[0][1] == service):
            raise ValueError(f'{context}: incorrect output-valid timing')
        if offered:
            tag, _ = pending[0]
            if data != f'{answers[tag]:08x}':
                raise ValueError(f'{context}: input {tag} got {data}, expected {answers[tag]:08x}')
            if sink:
                pending.popleft()
                completed += 1
        if ready != (blocked is None and len(pending) < lanes):
            raise ValueError(f'{context}: incorrect input-ready timing')
        if accept:
            pending.append((index, service + latency))
        if blocked is None:
            service += 1
        cycle += 1

    if (phase != 'drained' or completed != FULL+RANDOM or discarded != lanes+1
            or not stalls or not gaps):
        raise ValueError(f'incomplete coverage: {completed=} {discarded=} {stalls=} {gaps=}')
    return dict(q=q, lanes=lanes, parallel=parallel, latency_cycles=latency,
                accepted_per_cycle=str(Fraction(lanes, latency)), saturated=FULL,
                randomized=RANDOM, verified_outputs=completed, reset_drops=discarded,
                blocked_output_cycles=stalls, source_gap_cycles=gaps, seed=SEED)


def run(work):
    gen = stimuli()
    samples = [next(gen) for _ in range(FULL+RANDOM)]
    answers = [expected(*v) for v in samples]
    with (work/'vectors.hex').open('w') as out:
        for a, b, c in samples:
            out.write(f'{a:032x}{b:032x}{c:08x}\n')
    rng = random.Random(SEED+1)
    with (work/'control.hex').open('w') as out:
        for _ in range(TIMEOUT):
            out.write(f'{2*int(rng.random() < .75) + int(rng.random() < .6)}\n')

    configs = [(q, l, 0) for q in (1, 2, 4, 8) for l in (1, 2, 4, 8) if q*l <= 8]
    for q, lanes, parallel in configs + [(8, 1, 1)]:
        params = dict(Q=q, LANES=lanes, PARALLEL=parallel, FULL=FULL,
                      RANDOM=RANDOM, TIMEOUT=TIMEOUT)
        subprocess.run(['iverilog', '-g2012', '-s', 'tb', '-o', 'sim',
                        *(f'-Ptb.{k}={v}' for k, v in params.items()),
                        HERE/'SerialDot.sv', HERE/'tb.sv'], cwd=work, check=True)
        proc = subprocess.run(['vvp', '-N', 'sim'], cwd=work, capture_output=True,
                              text=True, timeout=120)
        if proc.returncode:
            raise RuntimeError(proc.stdout[-500:] + proc.stderr)
        row = check(proc.stdout, answers, q, lanes, parallel)
        print(f'PASS Q={q} LANES={lanes} PARALLEL={parallel}: {row["verified_outputs"]} outputs')
        yield row


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--output', type=Path, default=HERE/'verification.csv')
    args = parser.parse_args()
    with tempfile.TemporaryDirectory() as tmp:
        rows = list(run(Path(tmp)))
    with args.output.open('w', newline='') as out:
        writer = csv.DictWriter(out, list(rows[0]), lineterminator='\n')
        writer.writeheader()
        writer.writerows(rows)


if __name__ == '__main__':
    main()
