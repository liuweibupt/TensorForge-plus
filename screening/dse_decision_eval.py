#!/usr/bin/env python3
"""Evaluate matched, held-out TCAD design decisions against archived area and power."""
from __future__ import annotations

import argparse
import csv
import math
import statistics
from collections import defaultdict
from itertools import product
from pathlib import Path

DATA = Path(__file__).resolve().parent / "data"
BUNDLE = DATA / "dse_decision"
MOVE_TABLE = DATA / "movement_scaling/movement_full49_dc_20260919.csv"
EXPECTED_SHAPES = ((4, 4), (8, 8), (16, 16), (1, 256), (2, 128), (4, 64), (8, 32))
EXPECTED_TOPOLOGIES = ("broadcast", "mixed", "systolic", *(
    f"grouped_r{g}_c{g}" for g in (2, 4, 8, 16)
))


def read(path):
    with path.open(newline="") as stream:
        return list(csv.DictReader(stream))


def write(path, rows):
    with path.open("w", newline="") as stream:
        writer = csv.DictWriter(stream, rows[0], lineterminator="\n")
        writer.writeheader()
        for row in rows:
            writer.writerow({k: f"{v:.9f}".rstrip("0").rstrip(".") if isinstance(v, float) else v
                             for k, v in row.items()})


def candidate(dataset, contract, name, prediction, observed):
    values = (*prediction, *observed)
    if not all(math.isfinite(v) and v > 0 for v in values):
        raise ValueError(f"invalid PPA for {dataset}/{contract}/{name}: {values}")
    return dict(dataset=dataset, contract=contract, candidate=name,
                pred_area_um2=prediction[0], pred_power_mw=prediction[1],
                observed_area_um2=observed[0], observed_power_mw=observed[1])


def ppa(row):
    return float(row["area_um2"]), float(row["total_power_mw"])


def post_product(source, ridge):
    """Hold out a complete K, including its DDDD reference and every ablation."""
    anchors = {"DDDD"} | {"D" * i + p + "D" * (3-i) for i, p in product(range(4), "FU")}
    policies = anchors | {"UUDD", "UUUD", "UUUU", "FFFF"}
    widths = (16, 32, 64)
    width_rows = [r for r in ridge if r["precision_set"] == "INT8INT4" and int(r["dimK"]) in widths]
    prior = {int(r["dimK"]): (float(r["pred_area_um2"]), float(r["pred_power_mw"])) for r in width_rows}
    if len(width_rows) != len(widths) or prior.keys() != set(widths):
        raise ValueError("missing released INT8INT4 width priors")
    index = {(int(r["dimK"]), r["policy"]): ppa(r) for r in source}
    if len(source) != 39 or index.keys() != set(product(widths, policies)):
        raise ValueError("expected 13 unique policies at each of three widths")
    for r in source:
        if (r["flow"], r["technology"], r["corner"], r["clk_mhz"], r["power_method"],
            r["accepted_results_per_cycle"]) != (
                "gated", "22nm_ULP", "tt0p9v25c", "1410.0", "dc_vectorless", "1.0"):
            raise ValueError("unexpected PE measurement contract")
    for k in widths:
        train = [w for w in widths if w != k]
        base = {p: [prior[k][j] * statistics.mean(index[w,p][j] / prior[w][j] for w in train)
                    for j in (0, 1)] for p in anchors}
        for policy in sorted(policies):
            # Each one-stage substitution contributes its departure from DDDD.
            substitutions = ["D" * i + p + "D" * (3-i) for i, p in enumerate(policy) if p != "D"]
            pred = [base["DDDD"][j] + sum(base[p][j] - base["DDDD"][j] for p in substitutions)
                    for j in (0, 1)]
            yield candidate("post_product", f"K{k}", policy, pred, index[k,policy])


def arrays(rows):
    """Use the same topology, policy and activity on the other array shape."""
    profiles = ("balanced_rotate8", "alternating", "posit_heavy", "fp_heavy", "int_heavy")
    shapes = {"2x2x16": 4, "4x2x16": 8}
    index = {(r["stimulus_profile"], r["shape"], r["topology"]): r for r in rows}
    if len(index) != len(rows) or index.keys() != set(product(profiles, shapes, EXPECTED_TOPOLOGIES[:3])):
        raise ValueError("incomplete or duplicate activity matrix")
    for (profile, shape, topology), row in sorted(index.items()):
        other = next(s for s in shapes if s != shape)
        partner = index[profile, other, topology]
        if float(row["minimum_slack_ns"]) < 0:
            raise ValueError("timing-infeasible contract")
        for policy in ("DDDD", "FFFF", "UUUU"):
            fields = [policy.lower() + suffix for suffix in ("_area_um2", "_power_mw")]
            yield candidate("array", f"{shape}/{topology}/{profile}", policy,
                            [float(partner[k]) * shapes[shape] / shapes[other] for k in fields],
                            [float(row[k]) for k in fields])


def movement_structure(row):
    """Count skew and forwarding stages for K=16 and eight-bit operands."""
    m, n = int(row["dim_m"]), int(row["dim_n"])
    topology = row["topology"]
    if topology == "broadcast":
        a, b, fanout = 0, 0, max(m, n)
    elif topology == "mixed":
        a, b, fanout = sum(range(m)), n * (m - 1), n
    else:
        g = 1 if topology == "systolic" else int(row["group_rows"])
        if g < 1 or (g > 1 and topology != f"grouped_r{g}_c{g}"):
            raise ValueError("invalid local broadcast edge")
        a = sum(i // g for i in range(m)) + m * ((n - 1) // g)
        b = sum(i // g for i in range(n)) + n * ((m - 1) // g)
        fanout = min(g, max(m, n))
    bits = a * 131 + b * 129  # 128 payload bits, valid on both paths, mode on A
    if (f"{m}x{n}x16", m*n, bits, fanout) != (
            row["shape"], int(row["pe_count"]), int(row["movement_register_bits"]),
            int(row["max_operand_pe_fanout"])):
        raise ValueError("movement structure disagrees with the RTL contract")
    return bits, fanout


def movement(source):
    keys = {(int(r["dim_m"]), int(r["dim_n"]), r["topology"]) for r in source}
    if len(source) != 49 or keys != {(m,n,t) for m,n in EXPECTED_SHAPES for t in EXPECTED_TOPOLOGIES}:
        raise ValueError("expected seven complete and unique movement shapes")
    by_shape = defaultdict(list)
    for r in source:
        bits, fanout = movement_structure(r)
        if (r["technology"], r["corner"], r["clock_mhz"], r["power_method"]) != (
                "22nm_ULP", "tt0p9v25c", "1410.0", "separate_pe_and_movement_input_vcd_to_saif_gated"):
            raise ValueError("unexpected movement measurement contract")
        by_shape[r["shape"]].append((r, bits, fanout))
    for shape in sorted(by_shape):
        train = [entry for s, group in by_shape.items() if s != shape for entry in group]
        leaf = {(float(r["pe_area_um2"]), float(r["pe_power_mw"])) for r, _, _ in train}
        if len(leaf) != 1:
            raise ValueError("expected a common mapped PE in the training folds")
        area, power = leaf.pop()
        denom = sum(bits**2 for _, bits, _ in train)
        rates = [sum(bits * float(r[key]) for r,bits,_ in train) / denom
                 for key in ("movement_area_um2", "movement_power_mw")]
        for r, bits, fanout in sorted(by_shape[shape], key=lambda entry: entry[0]["topology"]):
            count = int(r["pe_count"])
            pred = (count*area + bits*rates[0], count*power + bits*rates[1])
            obs = (float(r["total_area_um2"]), float(r["estimated_total_power_mw"]))
            for gate in ("all", "fanout_le4"):
                if gate == "all" or fanout <= 4:
                    yield candidate("movement", f"{shape}/{gate}", r["topology"], pred, obs)


def rank(values):
    sorted_indices = sorted(range(len(values)), key=values.__getitem__)
    ranks = [0.] * len(values)
    i = 0
    while i < len(values):
        end = i + 1
        while end < len(values) and values[sorted_indices[end]] == values[sorted_indices[i]]:
            end += 1
        for j in sorted_indices[i:end]:
            ranks[j] = (i + end - 1) / 2
        i = end
    return ranks


def spearman(xs, ys):
    if min(len(set(xs)), len(set(ys))) < 2:
        return ""
    return statistics.correlation(rank(xs), rank(ys))


def frontier(costs):
    """Preserve all tied implementations on a nondominated cost vector."""
    return {i for i, (a,p) in enumerate(costs)
            if not any(b <= a and q <= p and (b < a or q < p) for b,q in costs)}


def evaluate(rows):
    groups = defaultdict(list)
    for row in rows:
        groups[row["dataset"], row["contract"]].append(row)
    scores = []
    for (dataset, contract), group in sorted(groups.items()):
        names = [r["candidate"] for r in group]
        if len(names) != len(set(names)):
            raise ValueError("duplicate candidate in contract")
        pred = [(r["pred_area_um2"], r["pred_power_mw"]) for r in group]
        obs = [(r["observed_area_um2"], r["observed_power_mw"]) for r in group]
        row = dict(dataset=dataset, contract=contract, n=len(names))
        for j, metric in enumerate(("area", "power")):
            chosen = min(range(len(names)), key=lambda i: (pred[i][j], pred[i][1-j], names[i]))
            oracle = min(point[j] for point in obs)
            row.update({metric+"_selected": names[chosen],
                        metric+"_oracle": "|".join(sorted(n for n,c in zip(names,obs) if c[j] == oracle)),
                        metric+"_top1_hit": int(obs[chosen][j] == oracle),
                        metric+"_regret_pct": 100*(obs[chosen][j]/oracle - 1),
                        metric+"_spearman": spearman([c[j] for c in pred], [c[j] for c in obs])})
        pf, true = frontier(pred), frontier(obs)
        # Worst multiplicative coverage gap of the selected set on the true front.
        regret = max(min(max(obs[i][j]/obs[t][j] for j in (0,1)) for i in pf) for t in true) - 1
        row.update(pred_pareto="|".join(sorted(names[i] for i in pf)),
                   observed_pareto="|".join(sorted(names[i] for i in true)),
                   pareto_recall=len(pf & true)/len(true), pareto_precision=len(pf & true)/len(pf),
                   pareto_regret_pct=100*max(0., regret))
        scores.append(row)
    return scores


def replay():
    pe = [r for r in read(DATA / "component_ppa_all.csv") if r["flow"] == "gated"]
    points = list(post_product(pe, read(BUNDLE / "ridge_1410.csv")))
    points.extend(arrays(read(DATA / "component_array_precision_mix.csv")))
    points.extend(movement(read(MOVE_TABLE)))
    return points, evaluate(points)


def power_summary(points, scores):
    """Measure regret after evaluating every binding in each shortlist."""
    observed = defaultdict(dict)
    for r in points:
        if r["dataset"] == "array":
            observed[r["contract"]][r["candidate"]] = r["observed_power_mw"]
    groups = [s for s in scores if s["dataset"] == "array"]
    results = []
    for strategy in ("Pareto", "Top-1", "UUUU", "FFFF", "DDDD"):
        checked = 0
        regrets = []
        for s in groups:
            costs = observed[s["contract"]]
            choices = {"Pareto": s["pred_pareto"], "Top-1": s["power_selected"]}
            selected = choices.get(strategy, strategy).split("|")
            checked += len(selected)
            regrets.append(100 * (min(costs[p] for p in selected) / min(costs.values()) - 1))
        results.append(dict(strategy=strategy, checked=checked, hits=regrets.count(0),
                            mean=statistics.mean(regrets), worst=max(regrets)))
    return results


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, help="Write predictions and metrics to this directory")
    args = parser.parse_args()
    points, scores = replay()
    if args.output:
        args.output.mkdir(exist_ok=True, parents=True)
        write(args.output / "predictions.csv", points)
        write(args.output / "decision_metrics.csv", scores)
    print(f"{len(points)} candidates in {len(scores)} held-out comparisons")
    print("Array power     checked   hits     mean regret    worst regret")
    for row in power_summary(points, scores):
        print("{strategy:12} {checked:6}/90 {hits:5}/30 {mean:13.3f}% {worst:14.3f}%".format(**row))


if __name__ == "__main__":
    main()
