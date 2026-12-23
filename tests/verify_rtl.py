#!/usr/bin/env python3
"""Run the stand-alone RTL checks without leaving build products in the tree."""
import subprocess
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
RTL = ROOT / "RTL"
BUFFERS = RTL / "bitserial_and_posit8"
POSIT = BUFFERS / "posit8_buffer"
UINT = BUFFERS / "uint8_serial"


def main():
    with tempfile.TemporaryDirectory() as scratch:
        work = Path(scratch)

        def run(*args):
            subprocess.run(args, cwd=work, check=True)

        run(sys.executable, "-B", "-m", "pytest", "-q", "-p", "no:cacheprovider",
            POSIT / "test_reference.py")
        for test in (RTL / "component_binding/encoding/check.py", UINT / "verify.py",
                     UINT / "verify_pipeline.py", POSIT / "verify_posit_dot.py",
                     POSIT / "verify_transpose.py"):
            print(f"Checking {test.name}", flush=True)
            run(sys.executable, "-B", test, "--output", work / f"{test.stem}.csv")
        for flags in ([], ["-DPIPELINED_WRAPPER"]):
            run("iverilog", "-g2012", *flags, "-s", "slot_tb", "-o", "sim",
                *sorted((BUFFERS / "streaming_buffers").glob("*.sv")), ROOT / "tests/slot_tb.sv")
            run("vvp", "sim")
    print("RTL checks passed")


if __name__ == "__main__":
    main()
