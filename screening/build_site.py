#!/usr/bin/env python3
"""Project the public measurements into the static explorer's JSON payload."""
import argparse
import json
import sys
from fractions import Fraction
from pathlib import Path

sys.dont_write_bytecode = True
from dse_decision_eval import DATA, MOVE_TABLE, power_summary, read, replay

DEST = DATA.parents[1] / "site/data.js"


def project(rows, fields):
    def value(s):
        try:
            return float(Fraction(s))
        except ValueError:
            return s
    return [{k: value(row[k]) for k in fields.split()} for row in rows]


def render():
    points, scores = replay()
    buffers = DATA / "posit8_and_uint8"
    profiles = [r for r in read(buffers / "profiles.csv") if r["mhz"] == "1410"]
    uint = [r for clock in (800, 1410) for r in read(buffers / f"dc{clock}.csv")]
    payload = {
        "pe": project(read(DATA / "component_ppa_all.csv"),
                      "flow dimK policy area_um2 total_power_mw latency_cycles"),
        "strategies": power_summary(points, scores),
        "arrays": [r for r in points if r["dataset"] == "array"],
        "decisions": [r for r in scores if r["dataset"] == "array"],
        "transfer": project(read(DATA / "policy_transfer/transfer_matrix_summary.csv"),
                            "source_profile target_profile target_match_count mean_regret_pct max_regret_pct"),
        "posit": project(profiles, "profile bits_per_cycle interleave_lanes latency point area_um2 pj_per_dot"),
        "uint": project(uint, "clock_mhz realization bits_per_cycle interleave_lanes accepted_rate "
                              "area_um2 setup_slack_ns hold_slack_ns timing_pass"),
        "movement": project(read(MOVE_TABLE), "shape topology pe_count max_operand_pe_fanout latency_cycles "
                            "movement_register_bits movement_area_um2 movement_power_mw estimated_total_power_mw"),
    }
    return "const measurements = " + json.dumps(payload, allow_nan=False, indent=2) + ";\n"


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--check", action="store_true", help="Fail if the snapshot is stale")
    args = parser.parse_args()
    if args.check:
        if DEST.read_text(encoding="utf-8") != render():
            sys.exit("Rebuild site/data.js with python3 screening/build_site.py")
    else:
        DEST.write_text(render(), encoding="utf-8")
