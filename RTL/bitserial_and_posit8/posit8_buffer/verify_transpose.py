#!/usr/bin/env python3
"""Verify the in-place input store under gaps, backpressure and reset."""
import argparse
import csv
from pathlib import Path
import subprocess
import tempfile

import verify_posit_dot as rtl


def verify(work):
    for q in (1, 2, 4):
        lanes = 8 // q
        top = f"PositTranspose #(.Q({q}), .LANES({lanes}))"
        text, inputs, cycles = rtl.steady(top, q, lanes, 709220, False)
        gap, vectors, n, blocked = rtl.stalled(top, q, lanes, False)
        for tb, data in [(text, inputs), (gap, vectors)]:
            (work / "vectors.hex").write_text(data)
            (work / "tb.sv").write_text(tb)
            subprocess.run(["iverilog", "-g2012", "-s", "tb", "-o", "sim", "tb.sv",
                            rtl.HERE / "PositTranspose.sv", rtl.HERE / "Posit8Math.sv"],
                           cwd=work, check=True)
            subprocess.run(["vvp", "-N", "sim"], cwd=work, check=True, timeout=180)
        yield dict(point=f"alt{q}_l{lanes}", q=q, lanes=lanes, steady_outputs=rtl.COUNT,
                   steady_cycles=cycles, directed_outputs=320, random_outputs=1024,
                   blocked_output_cycles=blocked, verified_outputs=rtl.COUNT+n)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, required=True)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory() as scratch:
        rows = list(verify(Path(scratch)))
    with args.output.open("w", newline="") as f:
        writer = csv.DictWriter(f, fieldnames=list(rows[0]), lineterminator="\n")
        writer.writeheader()
        writer.writerows(rows)
