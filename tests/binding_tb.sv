module binding_tb;
  reg clock = 0, reset = 1, io_inValid = 0;
  reg [1:0] io_mode;
  reg [8*`K-1:0] io_a, io_b;
  reg [28:0] io_accumulator, expected;
  reg valid, error;
  wire io_outValid, io_modeError;
  wire [28:0] io_out;
  `PE dut(.*);
  integer fd, fields, cycle = 0, checked = 0, invalid = 0;
  task tick;
    begin
      #2 clock = 1;
      #1 clock = 0;
    end
  endtask
  initial begin
    fd = $fopen("vectors.txt", "r");
    if (!fd) $fatal(1, "Missing vectors");
    repeat (2) tick();
    reset = 0;
    while (!$feof(fd)) begin
      fields = $fscanf(fd, "%h %h %h %h %h %h %h %h\n", io_inValid, io_mode,
                       io_a, io_b, io_accumulator, valid, error, expected);
      if (fields != 8) $fatal(1, "Invalid vector");
      tick();
      if (io_outValid !== valid || (valid && io_modeError !== error) ||
          (valid && !error && io_out !== expected))
        $fatal(1, "Cycle %0d expected %b:%b:%h got %b:%b:%h", cycle,
               valid, error, expected, io_outValid, io_modeError, io_out);
      cycle++;
      if (valid && !error) checked++;
      if (valid && error) invalid++;
    end
    if (checked != 143 || invalid != 1) $fatal(1, "Incomplete schedule");
    $display("PASS K=%0d outputs=%0d invalid=%0d", `K, checked, invalid);
    $finish;
  end
endmodule
