#!/usr/bin/env python3
"""Validate the entire distribution, then replay selection in a temporary directory."""
import csv
import hashlib
import json
import math
import re
import subprocess
import sys
import tempfile
from pathlib import Path
from urllib.parse import urlparse

import html5lib

ROOT = Path(__file__).resolve().parents[1]
DATA = ROOT / "screening/data"

# Build the deny list in pieces so the scanner can also inspect its own source.
# The base floating-point token covers every vendor and lookup-table prefix.
DENY = (
    "fp" + "4", "e2" + "m1", "n4_" + "e2", "float" + "4",
    "ven" + "tus", "yang" + "-env", "sm_" + "wrapper", "gpg" + "pu",
    "streaming_tc_" + "split_vs_unified", "tc-split" + "-vs-unified",
    "mm" + "a_fp", "mm" + "a_int", "tm" + "em", "ts" + "mc",
    "tc" + "bn", "ts1" + "n22", "/data" + "0/", "/ho" + "me/",
    "dcnxt" + "_shell", "dc_" + "shell", "ic" + "c2", "run_" + "dc.sh",
    "." + "db", "." + "lib", "." + "lef", "." + "tcl", "." + "ddc",
    "gd" + "fs", "fda" + "_lp", "12" + "nm", "12" + "-nm",
)
TOKENS = tuple(token.encode() for token in DENY)
CONFIG = re.compile(
    rb"nbits\s*=\s*4\s*,\s*exponent_?bits\s*=\s*2\b|"
    rb"floatformatconfig\s*\(\s*4\s*,\s*2\s*\)|"
    rb"\b4[ -]?bit\s+float|fp[ _-]+4\b|e2[ _-]+m1\b|\b12\s+nm\b"
)
EXTENSIONS = {".sv", ".svh", ".sc", ".scala", ".py", ".csv", ".html", ".js",
              ".css", ".png", ".md", ".json", ".jsonl"}
# Reviewed originals. A compressed image cannot be verified by a text scan alone.
IMAGES = {
    "img/tcad_bitserial_contracts.png": "7ed495187109ef935d5d61fefa5c397f1bf8ac0bf10104202ad4667d4f04810f",
    "img/tcad_collector_128.png": "c9309411836dbb4c4fdff5cae74f122904b6c3decd6421701d3c1351d8106dcc",
    "img/tcad_component_array_ranking.png": "046ab4ee2a16eae7c42a6dacf98d4910f6055284215396f8fd84ba0ef919f2cc",
    "img/tcad_component_reuse_ablation.png": "0c624a6124ba75dc81b64fc766cc900a880017f0a4d14cad6f1f1cb8207105b1",
    "img/tcad_dot_costs.png": "cf0438b562929ec78837bd7227d98261b148c35018e1e62c6c75ec1c8df2d71d",
    "img/tcad_movement_square_tradeoff.png": "3929b112a07f8a7a8fd13972fbfd36855f75f6d186f5395022057f927c3db96f",
    "img/tcad_policy_transfer.png": "518df62d14a225c77d78f89717073455001d2904c0dedfa6ed3c906e7762a123",
}
ROWS = {
    "component_array_precision_mix.csv": 30,
    "component_ppa_all.csv": 78,
    "dse_decision/decision_metrics.csv": 47,
    "dse_decision/predictions.csv": 203,
    "dse_decision/ridge_1410.csv": 45,
    "dse_decision/runtime.csv": 35,
    "movement_scaling/movement_full49_dc_20260919.csv": 49,
    "policy_transfer/fixed_policy_summary.csv": 3,
    "policy_transfer/power_stress_summary.csv": 6,
    "policy_transfer/transfer_matrix_summary.csv": 25,
    "posit8_and_uint8/dc1410.csv": 11,
    "posit8_and_uint8/dc800.csv": 11,
    "posit8_and_uint8/dots.csv": 26,
    "posit8_and_uint8/posit_ppa_gated.csv": 24,
    "posit8_and_uint8/profiles.csv": 24,
    "posit8_and_uint8/transpose.csv": 6,
}


def require(condition, message):
    if not condition:
        raise ValueError(message)


def scan(raw, path):
    lower = raw.lower()
    for token in TOKENS:
        require(token not in lower, f"Excluded token {token!r} in {path}")
    require(not CONFIG.search(lower), f"Excluded format or node in {path}")


def parse_json(text):
    def invalid(s):
        raise ValueError(f"Invalid JSON constant {s}")
    return json.loads(text, parse_constant=invalid)


def validate_table(path):
    with path.open(encoding="utf-8", newline="") as stream:
        reader = csv.reader(stream, strict=True)
        header = next(reader)
        require(all(header) and len(set(header)) == len(header), f"Invalid header in {path}")
        count = 0
        for count, fields in enumerate(reader, 1):
            require(len(fields) == len(header), f"Wrong column count at {path}:{count+1}")
            row = dict(zip(header, fields))
            require(row.get("technology", "22nm_ULP") == "22nm_ULP", f"Unexpected node in {path}")
            require((row.get("nbits"), row.get("exponent_bits")) != ("4", "2"), path)
            for value in fields:
                require(value.strip().lower() not in {"inf", "-inf", "nan", "infinity"}, path)
        require(count > 0, f"Empty CSV {path}")
        return count


def validate_html(path):
    parser = html5lib.HTMLParser(strict=True, namespaceHTMLElements=False)
    document = parser.parse(path.read_text(encoding="utf-8"))
    for node in document.iter():
        if node.tag == "script":
            require("src" in node.attrib and not node.text, f"Use external scripts in {path}")
        for name in ("src", "href"):
            link = node.get(name)
            if link and not urlparse(link).scheme and not link.startswith("#"):
                target = (path.parent / urlparse(link).path).resolve()
                require(target.is_relative_to(ROOT) and target.is_file(), f"Broken link {link}")


def check_rtl_inventory():
    # Preserve the reviewed source set. An extra generated top can contain
    # technology-specific cells even when its filename looks generic.
    allowed = {
        "component_binding/scala": (
            "ComponentReuseTypes ComponentReusePipeline ComponentReuseVerification "
            "ComponentReuseArray ComponentReuseArrayVerification CanonicalFormatCompare "
            "CanonicalFormatVerification PositDecode PositDecodeVerification Ti16Dot "
            "Ti16Verification MovementScalingArray MovementScalingArrayVerification "
            "BitSerialInt BitSerialFloat Generator"
        ),
        "component_binding/encoding": "encoders.sv encoded_pe.svh tb.sv integration_tb.sv check.py",
        "bitserial_and_posit8/uint8_serial": (
            "SerialDot.sv PipelinedDot.sv tb.sv verify.py verify_pipeline.py"
        ),
        "bitserial_and_posit8/posit8_buffer": (
            "Posit8Math.sv PositDot.sv PositTranspose.sv reference.py test_reference.py "
            "verify_posit_dot.py verify_transpose.py"
        ),
        "bitserial_and_posit8/streaming_buffers": (
            "CollectorDffBank.sv CollectorSlots.sv StreamSlotPair.sv PipelinedStreamSlotPair.sv ResidentWord.sv"
        ),
        "component_binding": "mill build.sc THIRD_PARTY.md",
    }
    rtl = ROOT / "RTL"
    expected = {rtl / directory / (name + ".scala" if directory.endswith("/scala") else name)
                for directory, names in allowed.items() for name in names.split()}
    actual = {f for f in rtl.rglob("*") if f.is_file() and not f.is_relative_to(rtl / "baseline")}
    require(actual == expected, f"Unexpected or missing RTL files {actual ^ expected}")


def audit_tree():
    images, tables, baseline = {}, {}, hashlib.sha256()
    files = 0
    for path in sorted(ROOT.rglob("*")):
        rel = path.relative_to(ROOT)
        scan(rel.as_posix().encode(), rel)
        require(not path.is_symlink(), f"Symlink {rel}")
        if path.is_dir():
            continue
        require(path.is_file(), f"Not a regular file {rel}")
        files += 1
        raw = path.read_bytes()
        scan(raw, rel)
        ext = path.suffix.lower()
        require(ext in EXTENSIONS or str(rel) in {".gitignore", "RTL/component_binding/mill"},
                f"Unreviewed file type {rel}")
        if ext == ".png":
            images[str(rel)] = hashlib.sha256(raw).hexdigest()
            continue
        source = raw.decode("utf-8")
        require("\0" not in source, f"Unexpected binary content in {rel}")
        if path.is_relative_to(ROOT / "RTL/baseline"):
            key = path.relative_to(ROOT / "RTL/baseline").as_posix()
            baseline.update(key.encode() + b"\0" + hashlib.sha256(raw).digest())
        if ext == ".csv":
            count = validate_table(path)
            if path.is_relative_to(DATA):
                tables[str(path.relative_to(DATA))] = count
        elif ext == ".json":
            parse_json(source)
        elif ext == ".jsonl":
            for line in source.splitlines():
                parse_json(line)
        elif ext == ".html":
            validate_html(path)
        elif ext == ".js":
            subprocess.run(["node", "--check", path], check=True)
            if str(rel) == "site/data.js":
                parse_json(source.removeprefix("const measurements = ").removesuffix(";\n"))
        elif ext == ".py":
            compile(source, str(rel), "exec")
    check_rtl_inventory()
    require(images == IMAGES, "Figures differ from the reviewed images")
    require(tables == ROWS, "Unexpected CSV inventory or row counts")
    require(baseline.hexdigest() == "8f6fe7a79d8cf15f19f525a99aa1667ee2adca4f1da5a762df9004c8e9ac9752",
            "Baseline differs from the reviewed source set")
    for file in ("index.html", "README.md", "site/index.html", "site/app.js", "site/data.js",
                 "site/style.css", "RTL/component_binding/scala/Generator.scala"):
        require((ROOT / file).is_file(), f"Missing {file}")
    print(f"PASS {files} files, {len(images)} figures, {len(tables)} tables, {sum(tables.values())} rows")


def run(script, *args):
    return subprocess.run([sys.executable, "-B", f"screening/{script}.py", *args],
                          cwd=ROOT, check=True, text=True, stdout=subprocess.PIPE).stdout


def replay(work):
    for script, expected in (("tensorforge_plus_components", 729),
                             ("tensorforge_plus_execution_axes", 1336)):
        print(run(script).strip())
        manifest = work / f"{script}.jsonl"
        run(script, "--output", manifest)
        scan(manifest.read_bytes(), manifest)
        ids = [parse_json(line)["candidate_id"] for line in manifest.read_text().splitlines()]
        require(len(set(ids)) == len(ids) == expected, f"Unexpected candidate set for {script}")
    print(run("tensorforge_plus_execution_screen", "--output-dir", work).strip())
    for name, n in (("dc800", 12), ("dc1410", 12), ("posit", 96)):
        require(validate_table(work / f"{name}_screen.csv") == n, name)
    print(run("dse_decision_eval", "--output", work).strip())
    for name in ("predictions.csv", "decision_metrics.csv"):
        with (work / name).open() as actual, (DATA / "dse_decision" / name).open() as expected:
            for a, b in zip(csv.reader(actual), csv.reader(expected), strict=True):
                for x, y in zip(a, b, strict=True):
                    if x != y:
                        require(math.isclose(float(x), float(y), rel_tol=1e-12, abs_tol=1e-9),
                                f"Replay mismatch in {name}")
    run("build_site", "--check")
    print("PASS screening replay, syntax and explorer snapshot")


if __name__ == "__main__":
    audit_tree()
    with tempfile.TemporaryDirectory() as directory:
        replay(Path(directory))
