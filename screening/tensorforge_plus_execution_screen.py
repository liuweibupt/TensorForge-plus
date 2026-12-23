#!/usr/bin/env python3
"""Minimum-area screens for two independent fixed-schedule, unit-scope studies.

Posit rates count decoded words. UINT8 rates count K=16 dot products. Both
use the no-stall acceptance rate from the execution manifest, with timing
checked against each experiment's own clock. IDs in a set are space-separated.
"""

import argparse
import csv
import math
import sys
from fractions import Fraction
from pathlib import Path

sys.dont_write_bytecode = True
if __package__:
    from .tensorforge_plus_execution_axes import enumerate_candidates
else:
    from tensorforge_plus_execution_axes import enumerate_candidates


DATA = Path(__file__).resolve().parent / "data/posit8_and_uint8"
SOURCES = {"posit": "posit_ppa_gated.csv", "dc800": "dc800.csv", "dc1410": "dc1410.csv"}
RATES = (Fraction(1, 8), Fraction(1, 4), Fraction(1, 2), Fraction(1))
ENCODINGS = {"parallel": "standard_posit_twos_complement", "stream": "serialposit_sign_magnitude"}


def read(path):
    with path.open(newline="") as stream:
        return list(csv.DictReader(stream))


def number(row, key):
    value = float(row[key])
    if not math.isfinite(value):
        raise ValueError(f"invalid {key}")
    return value


def matched(rows, study):
    """Join exactly once on (mode, realization, q, L). Keep the original IDs."""
    if study not in ("posit", "int"):
        raise ValueError(f"unknown study {study}")
    posit = study == "posit"
    expected = {
        (c.mode.name, c.realization, c.bits_per_cycle, c.interleave_lanes): c
        for c in enumerate_candidates()
        if c.schedule_granularity == "fixed" and c.integration_scope == "unit"
        and ((c.mode.family == "POSIT" and c.interleave_lanes == 1) if posit else c.mode.name == "INT8")
    }
    points = {}
    conditions = set()
    for row in rows:
        q = int(row["bits_per_cycle"])
        if posit:
            # At q=n both interfaces take one cycle. The full-width stream
            # remains sign-magnitude even though decoder_contract says parallel.
            arch = row["architecture"]
            if arch not in ENCODINGS or row["encoding"] != ENCODINGS[arch]:
                raise ValueError("invalid Posit input encoding")
            if (row["flow"], row["technology"], row["corner"], row["power_method"],
                number(row, "clk_mhz")) != ("gated", "22nm_ULP", "tt0p9v25c", "dc_vectorless", 1410):
                raise ValueError("inconsistent Posit measurement conditions")
            mode = f"POSIT{row['nbits']}_ES{row['es']}"
            key = mode, "bit_plane" if arch == "stream" else "bit_parallel", q, 1
            timing = number(row, "critical_path_slack_ns") >= 0
        else:
            # A six-column input describes one experiment. If extra technology
            # metadata is present, reject accidental merges of distinct runs.
            conditions.add(tuple(row.get(k) for k in ("technology", "corner", "clk_mhz", "clock_mhz")))
            if len(conditions) > 1:
                raise ValueError("mixed INT measurement conditions")
            key = "INT8", row["realization"], q, int(row["interleave_lanes"])
            timing = min(number(row, "setup_slack_ns"), number(row, "hold_slack_ns")) >= 0
        if key not in expected or key in points or number(row, "area_um2") <= 0:
            raise ValueError(f"unexpected, duplicate or invalid PPA point {key}")
        c = expected[key]
        if "candidate_id" in row and row["candidate_id"] != c.candidate_id:
            raise ValueError(f"candidate_id mismatch for {key}")
        if posit:
            energy = number(row, "total_power_mw") * c.cycles_per_operation * 1000 / float(row["clk_mhz"])
            if (int(row["cycles_per_word"]) != c.cycles_per_operation
                    or not math.isclose(number(row, "words_per_cycle"), float(c.accepted_throughput))
                    or energy <= 0 or not math.isclose(number(row, "energy_per_word_pj"), energy)):
                raise ValueError(f"inconsistent rate or energy for {key}")
        elif {"candidate_id", "cycles_per_operation", "accepted_rate"}.intersection(row):
            # The measured INT sweep records exact fractions. Validate both
            # contract fields before using the manifest to rank these points.
            try:
                latency = int(row["cycles_per_operation"])
                rate = Fraction(row["accepted_rate"])
            except (KeyError, TypeError, ValueError, ZeroDivisionError) as exc:
                raise ValueError(f"invalid INT latency or rate for {key}") from exc
            if latency != c.cycles_per_operation or rate != c.accepted_throughput:
                raise ValueError(f"inconsistent INT latency or rate for {key}")
        points[key] = (c, row, timing)
    if expected.keys() != points.keys():
        raise ValueError(f"missing {study} PPA points: {sorted(expected.keys() - points.keys())}")
    return [points[key] for key in sorted(points)]


def screen(rows, study):
    points = matched(rows, study)
    pools = {}
    for point in points:
        c, row, _ = point
        if study == "posit":
            for cap in sorted({1, 2, 4, c.mode.storage_bits}):
                if c.bits_per_cycle <= cap:
                    pools.setdefault((c.mode.name, row["encoding"], "decoder", cap), []).append(point)
        else:
            for pool in ("all", "temporal" if c.cycles_per_operation > 1 else "spatial"):
                pools.setdefault(("INT8", "uint8_dot_k16", pool, ""), []).append(point)

    def ids(group):
        return " ".join(c.candidate_id for c, _, _ in group)

    for (mode, encoding, pool, cap), group in pools.items():
        timed = [p for p in group if p[2]]
        for rate in RATES:
            eligible = [p for p in timed if p[0].accepted_throughput >= rate]
            result = dict(numeric_mode=mode, encoding=encoding, pool=pool, port_bits=cap,
                          min_rate=float(rate), candidate_ids=ids(group), timing_pass_ids=ids(timed),
                          feasible_ids=ids(eligible), candidate_id="", realization="", bits_per_cycle="",
                          interleave_lanes="", accepted_per_cycle="", area_um2="")
            if study == "posit":
                result["vectorless_pj_per_word"] = ""
            if eligible:
                c, row, _ = min(eligible, key=lambda p: (float(p[1]["area_um2"]), p[0].candidate_id))
                result.update(candidate_id=c.candidate_id, realization=c.realization,
                              bits_per_cycle=c.bits_per_cycle, interleave_lanes=c.interleave_lanes,
                              accepted_per_cycle=float(c.accepted_throughput), area_um2=row["area_um2"])
                if study == "posit":
                    # Saturated decoder energy, not power rescaled to the rate floor.
                    result["vectorless_pj_per_word"] = row["energy_per_word_pj"]
            yield result


def write(path, results):
    rows = list(results)
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.open("w", newline="") as stream:
        writer = csv.DictWriter(stream, fieldnames=rows[0], lineterminator="\n")
        writer.writeheader()
        writer.writerows(rows)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--only", choices=SOURCES)
    parser.add_argument("--output-dir", type=Path, help="Optional directory for detailed screens")
    args = parser.parse_args()
    for name, source in SOURCES.items():
        if args.only and name != args.only:
            continue
        study = "posit" if name == "posit" else "int"
        rows = list(screen(read(DATA / source), study))
        count = sum(bool(row["candidate_id"]) for row in rows)
        print(f"{name}: {count}/{len(rows)} feasible rate and interface constraints")
        if args.output_dir:
            write(args.output_dir / f"{name}_screen.csv", rows)
