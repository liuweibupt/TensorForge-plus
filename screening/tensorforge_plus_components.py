#!/usr/bin/env python3
"""Enumerate component-level sharing policies for TensorForge+."""

from __future__ import annotations

import argparse
import hashlib
import itertools
import json
from dataclasses import dataclass
from pathlib import Path
from typing import Iterator


PRECISION_MODES = (
    "FP16",
    "BF16",
    "FP8",
    "FP6",
    "INT8",
    "INT4",
    "POSIT4_ES1",
    "POSIT5_ES1",
    "POSIT6_ES1",
    "POSIT7_ES1",
    "POSIT8_ES1",
)
POLICY_NAMES = ("unified", "family", "dedicated")
EVIDENCE_STATUS = "symbolic_pre_legality"


@dataclass(frozen=True)
class ComponentSpec:
    name: str
    function: str


COMPONENTS = (
    ComponentSpec("decode", "input decode and unpack"),
    ComponentSpec("multiply", "mantissa or integer product"),
    ComponentSpec("align", "exponent alignment and shifting"),
    ComponentSpec("reduce", "adder-tree reduction"),
    ComponentSpec("normalize", "normalization, rounding, or integer bypass"),
    ComponentSpec("accumulate", "mode-specific accumulation and output conversion"),
)


@dataclass(frozen=True)
class SharingPolicy:
    name: str
    groups: tuple[tuple[str, ...], ...]


@dataclass(frozen=True)
class ComponentCandidate:
    policies: tuple[tuple[str, SharingPolicy], ...]

    @property
    def candidate_id(self) -> str:
        encoded = json.dumps(
            self.identity_record(), sort_keys=True, separators=(",", ":")
        ).encode("ascii")
        return hashlib.sha256(encoded).hexdigest()[:12]

    def policy_names(self) -> dict[str, str]:
        return {component: policy.name for component, policy in self.policies}

    def partitions(self) -> dict[str, tuple[tuple[str, ...], ...]]:
        return {component: policy.groups for component, policy in self.policies}

    def identity_record(self) -> dict[str, object]:
        return {
            "component_policies": self.policy_names(),
            "precision_partitions": self.partitions(),
        }

    def as_record(self) -> dict[str, object]:
        return {
            "candidate_id": self.candidate_id,
            **self.identity_record(),
            "evidence_status": EVIDENCE_STATUS,
        }


def precision_family_groups(
    precision_modes: tuple[str, ...],
) -> tuple[tuple[str, ...], ...]:
    if not precision_modes:
        raise ValueError("the required precision set cannot be empty")
    if len(precision_modes) != len(set(precision_modes)):
        raise ValueError("the required precision set cannot contain duplicates")
    predicates = (
        lambda mode: mode.startswith("FP") or mode == "BF16",
        lambda mode: mode.startswith("INT"),
        lambda mode: mode.startswith("POSIT"),
    )
    groups = tuple(
        tuple(mode for mode in precision_modes if predicate(mode))
        for predicate in predicates
    )
    covered = {mode for group in groups for mode in group}
    unsupported = set(precision_modes) - covered
    if unsupported:
        raise ValueError(f"unsupported precision families: {sorted(unsupported)}")
    return tuple(group for group in groups if group)


def policy_library(
    precision_modes: tuple[str, ...] = PRECISION_MODES,
) -> dict[str, SharingPolicy]:
    return {
        "unified": SharingPolicy("unified", (precision_modes,)),
        "family": SharingPolicy("family", precision_family_groups(precision_modes)),
        "dedicated": SharingPolicy(
            "dedicated", tuple((mode,) for mode in precision_modes)
        ),
    }


def validate_partition(
    groups: tuple[tuple[str, ...], ...],
    precision_modes: tuple[str, ...] = PRECISION_MODES,
) -> None:
    flattened = tuple(mode for group in groups for mode in group)
    if len(flattened) != len(set(flattened)):
        raise ValueError("a precision mode appears in more than one sharing group")
    if set(flattened) != set(precision_modes):
        raise ValueError("a sharing policy must cover the required precision set exactly")


def enumerate_candidates(
    precision_modes: tuple[str, ...] = PRECISION_MODES,
) -> Iterator[ComponentCandidate]:
    library = policy_library(precision_modes)
    for policy in library.values():
        validate_partition(policy.groups, precision_modes)
    for choices in itertools.product(POLICY_NAMES, repeat=len(COMPONENTS)):
        yield ComponentCandidate(
            tuple(
                (component.name, library[policy_name])
                for component, policy_name in zip(COMPONENTS, choices, strict=True)
            )
        )


def write_manifest(candidates: Iterator[ComponentCandidate], output: Path) -> int:
    output.parent.mkdir(parents=True, exist_ok=True)
    count = 0
    with output.open("w", encoding="utf-8") as manifest:
        for candidate in candidates:
            manifest.write(json.dumps(candidate.as_record(), sort_keys=True) + "\n")
            count += 1
    return count


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, help="Optional JSON Lines manifest")
    parser.add_argument(
        "--precision-mode",
        action="append",
        dest="precision_modes", choices=PRECISION_MODES,
        help="Required mode; repeat to override the default FP/INT/Posit set.",
    )
    args = parser.parse_args()
    precision_modes = tuple(args.precision_modes or PRECISION_MODES)
    if args.output is None:
        print(f"Enumerated {sum(1 for _ in enumerate_candidates(precision_modes))} component-sharing candidates")
        return
    count = write_manifest(enumerate_candidates(precision_modes), args.output)
    print(f"Wrote {count} component-sharing candidates to {args.output}")


if __name__ == "__main__":
    main()
