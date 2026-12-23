// Define PE, K, ENCODER and TOP before compiling this wrapper.
module `TOP(input clock, reset, io_inValid, input [1:0] io_mode,
            input [8*`K-1:0] io_a, io_b, input [28:0] io_accumulator,
            output io_outValid, output [7:0] io_out, output io_modeError);
  localparam PE_LATENCY = 2 * $clog2(`K) + 5;
  wire pe_valid, pe_error;
  wire [28:0] canonical;
  `PE pe(clock, reset, io_inValid, io_mode, io_a, io_b, io_accumulator,
         pe_valid, canonical, pe_error);
  // ComponentReuseTop exports the canonical bits and valid, with no output mode.
  // Shift the tag alongside the non-stalling PE, including all intervening bubbles.
  reg [2*PE_LATENCY-1:0] modes;
  always @(posedge clock) modes <= {modes[2*PE_LATENCY-3:0], io_mode};
  wire [1:0] mode_at_output = pe_error ? 2'd3 : modes[2*PE_LATENCY-1 -: 2];
  `ENCODER encode(clock, reset, pe_valid, mode_at_output, canonical[28], canonical[27:18],
                 canonical[17:2], canonical[1], canonical[0], io_outValid, io_out, io_modeError);
endmodule
