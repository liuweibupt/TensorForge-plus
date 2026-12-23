// K=16 has 13 canonical stages and one registered format encoder.
module integration_tb;
  reg clock = 0, reset, io_inValid;
  reg [1:0] io_mode;
  reg [127:0] io_a, io_b;
  reg [28:0] io_accumulator;
  wire io_outValid, io_modeError;
  wire [7:0] io_out;
  `TOP dut(.*);
  localparam [28:0] ZERO = 29'd2, SPECIAL = 29'd1;
  localparam [28:0] ONE = {1'b0, 10'd0, 16'h8000, 2'b00};
  localparam STAGES = 14;
  reg [STAGES-1:0] valid_q = 0;
  reg [8:0] expected_q [0:STAGES-1];
  integer cycles = 0, checked = 0;
  task automatic tick(input bit valid, input [1:0] mode,
                      input [7:0] a, b, input [28:0] acc,
                      input [8:0] expected);
    begin
      io_inValid = valid;
      io_mode = mode;
      io_a = a;
      io_b = b;
      io_accumulator = acc;
      for (integer i=STAGES-1; i>0; i=i-1) expected_q[i] = expected_q[i-1];
      expected_q[0] = expected;
      valid_q = reset ? 0 : {valid_q[STAGES-2:0], valid};
      #2; clock = 1; #1;
      if (io_outValid !== valid_q[STAGES-1])
        $fatal(1, "valid mismatch cycle %0d, expected %b got %b", cycles, valid_q[STAGES-1], io_outValid);
      if (io_outValid) begin
        if ({io_modeError, io_out} !== expected_q[STAGES-1])
          $fatal(1, "data mismatch cycle %0d, expected %h got %b:%h",
                 cycles, expected_q[STAGES-1], io_modeError, io_out);
        checked++;
      end
      clock = 0;
      cycles++;
    end
  endtask
  initial begin
    reset = 1;
    tick(0, 0, 0, 0, ZERO, 0);
    reset = 0;
    // One nonzero product in lane 0. The other fifteen products are zero.
    tick(1, 0, 'h40, 'h40, ZERO, 'h040);
    tick(1, 1, 'h38, 'h38, ZERO, 'h038);
    tick(1, 2, 'h01, 'h01, ZERO, 'h001);
    tick(1, 3, 0, 0, ZERO, 'h100);
    tick(0, 2, 'h81, 'h80, ONE, 0);
    tick(1, 1, 'h38, 'h38, ONE, 'h040);
    tick(1, 2, 'h01, 'h01, ONE, 'h002);
    tick(1, 0, 'h40, 'h40, ONE, 'h050);
    tick(0, 3, 0, 0, SPECIAL, 0);
    tick(1, 2, 'hff, 'h01, ZERO, 'h0ff);
    tick(1, 0, 'hc0, 'h40, ZERO, 'h0c0);
    tick(1, 1, 'hb8, 'h38, ZERO, 'h0b8);
    tick(1, 0, 'h80, 'h40, ZERO, 'h080); // NaR
    tick(1, 1, 'h78, 'h38, ZERO, 'h07c); // merged FP special
    tick(1, 2, 0, 0, SPECIAL, 'h100);     // INT cannot represent special
    tick(1, 0, 0, 0, ZERO, 0);
    tick(1, 1, 0, 0, ZERO, 0);
    tick(1, 2, 0, 0, ZERO, 0);
    repeat (STAGES) tick(0, 0, 0, 0, ZERO, 0);
    if (checked != 16) $fatal(1, "wrong output count %0d", checked);
    $display("PASS %0d outputs %0d cycles", checked, cycles);
    $finish;
  end
endmodule
