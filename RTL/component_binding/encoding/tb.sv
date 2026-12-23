module tb;
  reg clock = 0;
  reg reset, valid, sign_bit, is_zero, is_special;
  reg [1:0] mode;
  reg signed [9:0] scale;
  reg [15:0] significand;
  reg [8:0] expected;
  wire [8:0] shared_code, dedicated_code;
  wire sv, dv;
  EncoderShared shared_dut(clock, reset, valid, mode, sign_bit, scale, significand,
                           is_zero, is_special, sv, shared_code[7:0], shared_code[8]);
  EncoderDedicated dedicated_dut(clock, reset, valid, mode, sign_bit, scale, significand,
                                  is_zero, is_special, dv, dedicated_code[7:0], dedicated_code[8]);
  integer fd, n, count = 0;
  initial begin
    fd = $fopen("vectors.txt", "r");
    if (!fd) $fatal(1, "missing vectors");
    while (!$feof(fd)) begin
      n = $fscanf(fd, "%d %d %d %d %d %d %d %d %d", reset, valid, mode, sign_bit,
                  scale, significand, is_zero, is_special, expected);
      if (n == 9) begin
        #2; clock = 1; #1;
        if (shared_code !== expected || dedicated_code !== expected ||
            sv !== (valid && !reset) || dv !== sv)
          $fatal(1, "input #%0d mode=%d sign=%d scale=%d sig=%h expected=%h shared=%h dedicated=%h",
                 count, mode, sign_bit, scale, significand, expected, shared_code, dedicated_code);
        count = count + (valid && !reset);
        clock = 0;
      end else if (!$feof(fd)) $fatal(1, "malformed input row");
    end
    $display("PASS %0d", count);
    $finish;
  end
endmodule
