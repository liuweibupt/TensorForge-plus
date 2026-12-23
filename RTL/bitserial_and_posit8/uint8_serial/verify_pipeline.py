#!/usr/bin/env python3
"""Replay the SerialDot edge checks on 2-, 4- and 8-stage spatial pipelines."""
import argparse
import csv
from itertools import islice
from pathlib import Path
import random
import subprocess
import tempfile

from verify import FULL, RANDOM, SEED, TIMEOUT, check, expected, stimuli

HERE = Path(__file__).resolve().parent
DEPTHS = (2, 4, 8)

# The saturated serial schedule with L = 8/Q has a latency and capacity
# of L and admits one request per advancing edge. Only the bench and
# checker use these schedule parameters. The hardware receives DEPTH alone.
ADAPTER = """\
module SerialDot #(parameter integer Q=1, LANES=8, PARALLEL=1) (
    input wire clk, reset, in_valid, out_ready,
    input wire [127:0] a, b, input wire [31:0] c,
    output wire in_ready, out_valid, output wire [31:0] result
);
    PipelinedDot #(.DEPTH(LANES)) pipe (.*);
endmodule
"""


def run(work):
    samples = list(islice(stimuli(), FULL + RANDOM))
    answers = [expected(*v) for v in samples]
    (work / "vectors.hex").write_text("".join(
        f"{a:032x}{b:032x}{c:08x}\n" for a, b, c in samples))
    rng = random.Random(SEED + 1)
    (work / "control.hex").write_text("".join(
        f"{2 * int(rng.random() < .75) + int(rng.random() < .6)}\n" for _ in range(TIMEOUT)))
    (work / "adapter.sv").write_text(ADAPTER)

    for depth in DEPTHS:
        params = dict(Q=8 // depth, LANES=depth, PARALLEL=1, FULL=FULL,
                      RANDOM=RANDOM, TIMEOUT=TIMEOUT)
        subprocess.run(["iverilog", "-g2012", "-s", "tb", "-o", "sim",
                        *(f"-Ptb.{k}={v}" for k, v in params.items()),
                        HERE / "PipelinedDot.sv", "adapter.sv", HERE / "tb.sv"],
                       cwd=work, check=True)
        proc = subprocess.run(["vvp", "-N", "sim"], cwd=work, capture_output=True,
                              text=True, timeout=120)
        if proc.returncode:
            raise RuntimeError(proc.stdout[-500:] + proc.stderr)
        row = check(proc.stdout, answers, 8 // depth, depth, 1)
        print(f'PASS DEPTH={depth} {row["verified_outputs"]} outputs, '
              f'{row["reset_drops"]} canceled, {row["blocked_output_cycles"]} stalled cycles')
        yield {"depth": depth, **{k: v for k, v in row.items()
                                  if k not in ("q", "lanes", "parallel")}}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, help="optional verification CSV")
    args = parser.parse_args()
    with tempfile.TemporaryDirectory() as tmp:
        rows = list(run(Path(tmp)))
    if args.output:
        with args.output.open("w", newline="") as f:
            writer = csv.DictWriter(f, fieldnames=list(rows[0]), lineterminator="\n")
            writer.writeheader()
            writer.writerows(rows)


if __name__ == "__main__":
    main()
