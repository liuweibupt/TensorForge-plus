`timescale 1ns/1ps
module slot_tb #(parameter DEPTH = 32);
    localparam ADDR_BITS = $clog2(DEPTH);
    logic clock = 0;
    logic active_slot, issue, fill;
    logic [ADDR_BITS-1:0] read_addr, write_addr;
    logic [2047:0] write_data, read_data;
    logic [2047:0] expected [0:1][0:DEPTH-1];
    integer reads = 0, writes = 0, simultaneous = 0;
`ifdef PIPELINED_WRAPPER
    bit pending_read = 0;
    logic [2047:0] pending_data;
    PipelinedStreamSlotPair #(.DEPTH(DEPTH)) dut (.*);
`else
    StreamSlotPair #(.DEPTH(DEPTH)) dut (.*);
`endif
    always #5 clock = !clock;

    task automatic transaction(input bit active, rd, wr, input integer ra, wa, generation);
        begin
            @(negedge clock);
            active_slot = active;
            issue = rd;
            fill = wr;
            read_addr = ra;
            write_addr = wa;
            for (integer i = 0; i < 64; i++)
                write_data[i*32 +: 32] = (generation * 32'h9e3779b9)
                    ^ (wa * 32'h5bd1e995) ^ (i * 32'h27d4eb2d);
            @(posedge clock);
            #2;
`ifdef PIPELINED_WRAPPER
            if (pending_read && read_data !== pending_data)
                $fatal(1, "incorrect pipelined read: depth %0d", DEPTH);
            pending_read = rd;
            if (rd) pending_data = expected[active][ra];
`else
            if (rd) begin
                if (read_data !== expected[active][ra])
                    $fatal(1, "incorrect read: depth %0d slot %0d addr %0d", DEPTH, active, ra);
            end
`endif
            if (rd) reads++;
            if (wr) begin
                expected[!active][wa] = write_data;
                writes++;
            end
            if (rd && wr) simultaneous++;
        end
    endtask

    initial begin
        active_slot = 0;
        issue = 0;
        fill = 0;
        read_addr = 0;
        write_addr = 0;
        write_data = 0;
        // Fill slot 1, then alternate roles while reading and writing all rows.
        for (integer i = 0; i < DEPTH; i++)
            transaction(0, 0, 1, 0, i, 1);
        for (integer pass = 1; pass <= 3; pass++)
            for (integer i = 0; i < DEPTH; i++)
                transaction(pass % 2, 1, 1, i, DEPTH-1-i, pass+1);
        // Switch the active slot on every read and inject idle cycles.
        for (integer i = 0; i < DEPTH; i++) begin
            transaction(i % 2, 0, 0, 0, 0, 0);
            transaction(i % 2, 1, 0, i, 0, 0);
        end
`ifdef PIPELINED_WRAPPER
        transaction(0, 0, 0, 0, 0, 0); // Check the last read.
`endif
        $display("PASS depth=%0d reads=%0d writes=%0d simultaneous=%0d",
                 DEPTH, reads, writes, simultaneous);
        $finish;
    end
endmodule
