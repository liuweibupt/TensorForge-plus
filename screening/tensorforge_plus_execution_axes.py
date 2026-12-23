#!/usr/bin/env python3
"""Enumerate explicit spatial/temporal execution contracts for TensorForge+."""

from __future__ import annotations

import argparse
import hashlib
import itertools
import json
import math
from dataclasses import dataclass
from fractions import Fraction
from pathlib import Path
from typing import Iterator


PLANE_GROUP_CHOICES = (1, 2, 4)
SCHEDULE_GRANULARITIES = ("fixed", "layer", "tile", "channel_window")
INTEGRATION_SCOPES = ("unit", "broadcast", "mixed", "systolic")
REALIZATIONS = ("bit_parallel", "bit_plane")
EVIDENCE_STATUS = "contract_manifest_only"


@dataclass(frozen=True)
class NumericMode:
    name: str
    family: str
    storage_bits: int
    serialized_bits: int
    serialized_field: str


REFERENCE_MODES = (
    NumericMode(
        name="INT4", family="INT", storage_bits=4,
        serialized_bits=4, serialized_field="full_operand",
    ),
    NumericMode(
        name="INT8", family="INT", storage_bits=8,
        serialized_bits=8, serialized_field="full_operand",
    ),
    NumericMode(
        name="INT12", family="INT", storage_bits=12,
        serialized_bits=12, serialized_field="full_operand",
    ),
    NumericMode(
        name="FP16_M11", family="IEEE_FP", storage_bits=16,
        serialized_bits=11, serialized_field="significand",
    ),
    *(
        NumericMode(
            name=f"POSIT{width}_ES1",
            family="POSIT",
            storage_bits=width,
            serialized_bits=width,
            serialized_field="serialposit_word",
        )
        for width in range(4, 9)
    ),
)


@dataclass(frozen=True)
class ExecutionCandidate:
    mode: NumericMode
    realization: str
    bits_per_cycle: int
    interleave_lanes: int
    schedule_granularity: str
    integration_scope: str

    @property
    def cycles_per_operation(self) -> int:
        if self.realization == "bit_parallel":
            return 1
        return math.ceil(self.mode.serialized_bits / self.bits_per_cycle)

    @property
    def accepted_throughput(self) -> Fraction:
        return min(Fraction(1), Fraction(self.interleave_lanes, self.cycles_per_operation))

    @property
    def architecture_class(self) -> str:
        cycles = self.cycles_per_operation
        if self.realization == "bit_parallel":
            return "bit_parallel"
        if cycles == 1:
            return "spatial_bit_plane"
        if self.interleave_lanes == cycles:
            if self.bits_per_cycle == 1:
                return "interleaved_temporal"
            return "interleaved_spatiotemporal"
        return "temporal_bit_serial" if self.bits_per_cycle == 1 else "grouped_spatiotemporal"

    @property
    def decoder_contract(self) -> str:
        if self.mode.family == "POSIT":
            return "serial_posit_stream" if self.cycles_per_operation > 1 else "parallel_posit"
        if self.mode.family == "IEEE_FP":
            return "parallel_fp_decode_then_significand_planes"
        return "native_integer"

    @property
    def candidate_id(self) -> str:
        encoded = json.dumps(
            self.identity_record(), sort_keys=True, separators=(",", ":")
        ).encode("ascii")
        return hashlib.sha256(encoded).hexdigest()[:12]

    def identity_record(self) -> dict[str, object]:
        rate = self.accepted_throughput
        return {
            "numeric_mode": self.mode.name,
            "numeric_family": self.mode.family,
            "storage_bits": self.mode.storage_bits,
            "serialized_bits": self.mode.serialized_bits,
            "serialized_field": self.mode.serialized_field,
            "realization": self.realization,
            "bits_per_cycle": self.bits_per_cycle,
            "cycles_per_operation": self.cycles_per_operation,
            "interleave_lanes": self.interleave_lanes,
            "serialized_bit_lanes": self.bits_per_cycle * self.interleave_lanes,
            "accepted_ops_per_cycle": float(rate),
            "throughput_ratio": f"{rate.numerator}/{rate.denominator}",
            "schedule_granularity": self.schedule_granularity,
            "integration_scope": self.integration_scope,
            "architecture_class": self.architecture_class,
            "decoder_contract": self.decoder_contract,
            "evidence_status": EVIDENCE_STATUS,
        }

    def as_record(self) -> dict[str, object]:
        return {"candidate_id": self.candidate_id, **self.identity_record()}


def plane_group_options(serialized_bits: int) -> tuple[int, ...]:
    choices = {*PLANE_GROUP_CHOICES, serialized_bits}
    return tuple(sorted(choice for choice in choices if choice <= serialized_bits))


def interleave_options(cycles: int) -> tuple[int, ...]:
    choices = {cycles}
    lanes = 1
    while lanes < cycles:
        choices.add(lanes)
        lanes *= 2
    return tuple(sorted(choices))


def validate_mode(mode: NumericMode) -> None:
    if mode.storage_bits < 1:
        raise ValueError("storage_bits must be positive")
    if not 1 <= mode.serialized_bits <= mode.storage_bits:
        raise ValueError("serialized_bits must fit the storage representation")
    if mode.family not in {"INT", "IEEE_FP", "POSIT"}:
        raise ValueError(f"unsupported numeric family: {mode.family}")


def validate_candidate(candidate: ExecutionCandidate) -> None:
    if candidate.realization not in REALIZATIONS:
        raise ValueError(f"unsupported realization: {candidate.realization}")
    if not 1 <= candidate.bits_per_cycle <= candidate.mode.serialized_bits:
        raise ValueError("bits_per_cycle must fit the serialized field")
    if not 1 <= candidate.interleave_lanes <= candidate.cycles_per_operation:
        raise ValueError("interleave_lanes must be within the operation latency")
    if candidate.schedule_granularity not in SCHEDULE_GRANULARITIES:
        raise ValueError(f"unsupported schedule: {candidate.schedule_granularity}")
    if candidate.cycles_per_operation == 1 and candidate.schedule_granularity != "fixed":
        raise ValueError("single-cycle candidates cannot use temporal schedules")
    if candidate.integration_scope not in INTEGRATION_SCOPES:
        raise ValueError(f"unsupported integration scope: {candidate.integration_scope}")


def enumerate_candidates(
    modes: tuple[NumericMode, ...] = REFERENCE_MODES,
) -> Iterator[ExecutionCandidate]:
    if not modes:
        raise ValueError("at least one numeric mode is required")
    for mode, scope in itertools.product(modes, INTEGRATION_SCOPES):
        validate_mode(mode)
        parallel = ExecutionCandidate(
            mode=mode,
            realization="bit_parallel",
            bits_per_cycle=mode.serialized_bits,
            interleave_lanes=1,
            schedule_granularity="fixed",
            integration_scope=scope,
        )
        validate_candidate(parallel)
        yield parallel

        for bits_per_cycle in plane_group_options(mode.serialized_bits):
            cycles = math.ceil(mode.serialized_bits / bits_per_cycle)
            schedules = SCHEDULE_GRANULARITIES if cycles > 1 else ("fixed",)
            for lanes, schedule in itertools.product(interleave_options(cycles), schedules):
                candidate = ExecutionCandidate(
                    mode=mode,
                    realization="bit_plane",
                    bits_per_cycle=bits_per_cycle,
                    interleave_lanes=lanes,
                    schedule_granularity=schedule,
                    integration_scope=scope,
                )
                validate_candidate(candidate)
                yield candidate


def write_manifest(candidates: Iterator[ExecutionCandidate], output: Path) -> int:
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
        "--numeric-mode",
        action="append",
        choices=tuple(mode.name for mode in REFERENCE_MODES),
        help="Reference mode to include; repeat to override the complete mode set.",
    )
    args = parser.parse_args()
    selected_names = set(args.numeric_mode or ())
    modes = tuple(
        mode
        for mode in REFERENCE_MODES
        if not selected_names or mode.name in selected_names
    )
    if args.output is None:
        print(f"Enumerated {sum(1 for _ in enumerate_candidates(modes))} execution contracts")
        return
    count = write_manifest(enumerate_candidates(modes), args.output)
    print(f"Wrote {count} execution-contract candidates to {args.output}")


if __name__ == "__main__":
    main()
