`timescale 1ns/1ps
// Drive offers independently of the sink and hold each until accepted.
// The Python checker observes handshakes *before* each rising edge.
module tb #(
  parameter integer Q=1, LANES=1, PARALLEL=0,
  parameter integer FULL=512, RANDOM=1024, TIMEOUT=32768
);
  localparam integer LATENCY = 8/Q;
  reg clk = 0, reset, in_valid, out_ready;
  reg [127:0] a, b;
  reg [31:0] c;
  wire in_ready, out_valid;
  wire [31:0] result;
  SerialDot #(.Q(Q), .LANES(LANES), .PARALLEL(PARALLEL)) dut (.*);

  reg [287:0] vectors [0:FULL+RANDOM-1];
  reg [1:0] control [0:TIMEOUT-1];
  integer pos = 0, step;
  reg held = 0;

  task tick(input reg rst, offer, ready);
    begin
      reset = rst;
      in_valid = held || offer;
      out_ready = ready;
      // Vary unused inputs too: a multi-cycle dot must latch both vectors and C.
      {a,b,c} = in_valid ? vectors[pos] : ~vectors[(pos+1) % FULL];
      #2;
      $display("edge %0d %b%b%b%b%b %08h", pos, reset, in_valid, in_ready,
               out_valid, out_ready, result);
      held = !reset && in_valid && !in_ready;
      if (in_valid && in_ready && !reset) pos = pos + 1;
      clk = 1;
      #2;
      clk = 0;
    end
  endtask

  initial begin
    $readmemh("vectors.hex", vectors);
    $readmemh("control.hex", control);
    tick(1,0,1);
    // Abort after a single acceptance, then again with a blocked result.
    tick(0,1,1);
    tick(1,0,1);
    repeat (LATENCY+1) tick(0,0,1);
    repeat (LATENCY+5) tick(0,1,0);
    tick(1,1,0);
    repeat (LATENCY+1) tick(0,0,1);

    pos = 0;
    $display("saturated");
    repeat ((FULL/LANES)*LATENCY + LATENCY) tick(0, pos < FULL, 1);
    if (pos != FULL) $fatal(1, "saturated source did not finish");
    $display("random");
    for (step=0; step<TIMEOUT && pos<FULL+RANDOM; step=step+1)
      tick(0,control[step][1],control[step][0]);
    if (pos != FULL+RANDOM) $fatal(1, "timeout during randomized traffic");
    repeat (2*LATENCY+4) tick(0,0,1);
    $display("drained");
    $finish;
  end
endmodule
