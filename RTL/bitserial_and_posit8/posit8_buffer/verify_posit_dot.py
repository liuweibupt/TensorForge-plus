#!/usr/bin/env python3
"""Scoreboard for all K=16 Posit stream widths and context counts."""
import argparse
import csv
from pathlib import Path
import random
import subprocess
import tempfile

from reference import directed, dot

HERE = Path(__file__).resolve().parent
SEED = 20261212
COUNT = 512
PIPE = 8
POINTS = [(q, l) for q in (8, 4, 2, 1) for l in (1, 2, 4, 8) if q*l <= 8]


def samples(count):
    rng = random.Random(SEED)
    return [(rng.getrandbits(128), rng.getrandbits(128)) for _ in range(count)]


def pack(words, q, phase):
    """Lane 0, element 0 occupies the least significant Q bits."""
    shift = 8 - q*(phase+1)
    mask = (1 << q)-1
    packed = 0
    for lane, vector in enumerate(words):
        for i, byte in enumerate(vector.to_bytes(16, "little")):
            packed |= ((byte >> shift) & mask) << (q*(16*lane+i))
    return packed


def batches(data, q, lanes):
    assert (q, lanes) in POINTS and len(data) % lanes == 0
    for i in range(0, len(data), lanes):
        group = data[i:i+lanes]
        answers = [dot(a, b) for a, b in group]
        x, y = zip(*group)
        for phase in range(8//q):
            yield pack(x, q, phase), pack(y, q, phase), answers if phase+1 == 8//q else []


def vector(reset, valid, ready, accept, expected, x, y, width):
    flags = (reset << 4) | (valid << 3) | (ready << 2) | (accept << 1) | (expected is not None)
    return f"{flags:02x}{expected or 0:02x}{x:0{width//4}x}{y:0{width//4}x}\n"


def bench(top, width, length, period, prime, count, dump):
    return f"""`timescale 1fs/1fs
module tb;
  localparam integer W={width}, N={length}, PERIOD={period};
  reg clk=0, reset, in_valid, out_ready, exp_ready, exp_valid;
  reg [7:0] exp_result;
  reg [W-1:0] a,b;
  wire [7:0] result;
  wire out_valid, in_ready;
  {top} dut (.*);
  reg [2*W+12:0] stimulus [0:N-1];
  integer cycle, received;
  initial begin
    $readmemh("vectors.hex", stimulus);
    received=0;
    for(cycle=0; cycle<N; cycle=cycle+1) begin
      if (cycle=={prime} && {int(dump)}) begin
        $dumpfile("raw.vcd");
        $dumpvars(0, dut);
      end
      #1;
      {{reset,in_valid,out_ready,exp_ready,exp_valid,exp_result,a,b}}=stimulus[cycle];
      #(PERIOD/2-1);
      if (in_ready !== exp_ready || (!reset && out_valid !== exp_valid))
        $fatal(1,"handshake mismatch at %0d",cycle);
      if (!reset && exp_valid) begin
        if (result !== exp_result)
          $fatal(1,"at cycle %0d got %h expected %h",cycle,result,exp_result);
        if(out_ready) received=received+1;
      end
      clk=1; #(PERIOD-PERIOD/2); clk=0;
    end
    if(received!={count}) $fatal(1,"outputs %0d",received);
    $display("PASS {count} outputs");
    $finish;
  end
endmodule
"""


def steady(top, q, lanes, period, dump, count=COUNT):
    # Group i finishes reception at (i+1)*steps-1. Its first result is
    # visible before edge (i+1)*steps+PIPE. Capture a whole circular period.
    steps, width = 8//q, 16*q*lanes
    prime = steps+PIPE
    data = samples(count)
    answers = [dot(*d) for d in data]
    beats = list(batches(data, q, lanes))
    rows = [vector(1, 0, 1, 0, None, 0, 0, width)] * 3
    idx = 0
    for t in range(prime+len(beats)):
        a, b, _ = beats[t % len(beats)]
        expected = None
        if t >= prime and (t-prime) % steps < lanes:
            expected = answers[idx]
            idx += 1
        rows.append(vector(0, 1, 1, 1, expected, a, b, width))
    assert idx == count
    return bench(top, width, len(rows), period, prime+3, count, dump), "".join(rows), len(beats)


def stalled(top, q, lanes, exhaustive):
    width = 16*q*lanes
    data = list(directed()) + samples(1024)
    if exhaustive:
        data.extend((a,b) for a in range(256) for b in range(256))
    beats = list(batches(data, q, lanes))
    rng = random.Random(SEED+1)
    rows = [vector(1, 0, 1, 0, None, 0, 0, width)] * 3
    # Cancel an in-flight group and (if q<8) a partially assembled one.
    for x, y, _ in beats[:2*(8//q)-1]:
        rows.append(vector(0, 1, 1, 1, None, x, y, width))
    rows.append(vector(1, 0, 0, 0, None, 0, 0, width))
    due = {}
    index = tick = held = stalls = 0
    while index < len(beats) or due:
        valid = index < len(beats) and (held or rng.random() < .80)
        ready = rng.random() < .60
        advance = tick not in due or ready
        x, y, answers = beats[index] if valid else (0, 0, [])
        rows.append(vector(0, valid, ready, advance, due.get(tick), x, y, width))
        held = valid and not advance
        if not advance:
            stalls += 1
            continue
        due.pop(tick, None)
        if valid:
            for i, result in enumerate(answers):
                deadline = tick+1+PIPE+i
                assert deadline not in due
                due[deadline] = result
            index += 1
        tick += 1
    return (bench(top, width, len(rows), 1250000, 0, len(data), False),
            "".join(rows), len(data), stalls)


def simulate(work, bench_text, inputs):
    (work/"vectors.hex").write_text(inputs)
    (work/"tb.sv").write_text(bench_text)
    subprocess.run(["iverilog", "-g2012", "-s", "tb", "-o", "sim", "tb.sv",
                    HERE/"PositDot.sv", HERE/"Posit8Math.sv"], cwd=work, check=True)
    subprocess.run(["vvp", "-N", "sim"], cwd=work, check=True, timeout=180)


def verify(work):
    for q, lanes in POINTS:
        top = f"PositDot #(.Q({q}), .LANES({lanes}))"
        text, inputs, cycles = steady(top, q, lanes, 1250000, False)
        simulate(work, text, inputs)
        exhaustive = q == 8
        text, inputs, n, stalls = stalled(top, q, lanes, exhaustive)
        simulate(work, text, inputs)
        yield dict(point=f"pos{q}_l{lanes}", q=q, lanes=lanes, steady_outputs=COUNT,
                   steady_cycles=cycles, directed_outputs=320, random_outputs=1024,
                   single_products=65536 if exhaustive else 0,
                   blocked_output_cycles=stalls, verified_outputs=COUNT+n)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, required=True)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory() as tmp:
        rows = list(verify(Path(tmp)))
    with args.output.open("w", newline="") as f:
        writer = csv.DictWriter(f, fieldnames=list(rows[0]), lineterminator="\n")
        writer.writeheader()
        writer.writerows(rows)
