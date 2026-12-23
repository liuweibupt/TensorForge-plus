#!/usr/bin/env python3
"""Generate the measured PE sweep and replay independent Scala oracle vectors."""
from pathlib import Path
import csv
import shutil
import subprocess
import tempfile

ROOT = Path(__file__).resolve().parents[1]


def main():
    with tempfile.TemporaryDirectory() as tmp:
        work = Path(tmp) / "component_binding"
        shutil.copytree(ROOT / "RTL/component_binding", work,
                        ignore=shutil.ignore_patterns("out", "generated", ".bsp"))

        def run(*cmd):
            subprocess.run(cmd, cwd=work, check=True)

        run("./mill", "--no-server", "DotProduct.run", "--component-reuse")
        run("./mill", "--no-server", "DotProduct.runMain", "dotproduct.ComponentReuseVerification",
            "--vectors", "16", "32", "64")
        with (ROOT / "screening/data/component_ppa_all.csv").open(newline="") as f:
            sweep = [r for r in csv.DictReader(f) if r["flow"] == "gated"]
        if len({r["design"] for r in sweep}) != 39:
            raise ValueError("Expected 39 distinct PEs")
        for row in sweep:
            k, pe = row["dimK"], row["design"]
            print(pe, flush=True)
            shutil.copyfile(work / f"generated/K{k}.txt", work / "vectors.txt")
            compile_pe = ("iverilog", "-g2012", "-o", "sim", f"-DPE={pe}", f"-DK={k}",
                          f"generated/{pe}.sv")
            run(*compile_pe, "-s", "binding_tb", ROOT / "tests/binding_tb.sv")
            run("vvp", "sim")
            if k == "16" and row["policy"] in ("DDDD", "FFFF", "UUUU"):
                for encoder in ("EncoderShared", "EncoderDedicated"):
                    run(*compile_pe, "-s", "integration_tb", "-DTOP=EncodedPE", f"-DENCODER={encoder}",
                        "encoding/encoders.sv", "encoding/encoded_pe.svh", "encoding/integration_tb.sv")
                    run("vvp", "sim")
    print("All 39 PEs and six encoder combinations passed")


if __name__ == "__main__":
    main()
