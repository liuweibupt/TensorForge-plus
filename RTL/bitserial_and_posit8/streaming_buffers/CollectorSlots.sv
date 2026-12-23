// One full-vector read from the active slot and one full-vector write to the
// other slot can take place on the same clock. swap exchanges roles for the
// following issue. A registered slot tag selects the result of the last read.
module CollectorSlots #(
    parameter integer DEPTH = 2,
    parameter integer WIDTH = 512
) (
    input wire clock, reset, swap, read_enable, write_enable,
    input wire [$clog2(DEPTH)-1:0] read_addr, write_addr,
    input wire [WIDTH-1:0] data_in,
    output wire [WIDTH-1:0] data_out
);
    localparam BANK_WIDTH = 128;
    reg read_slot, result_slot;
    wire [WIDTH-1:0] slot_data [0:1];

    always @(posedge clock) begin
        if (reset) begin
            read_slot <= 0;
            result_slot <= 0;
        end else begin
            if (swap) read_slot <= !read_slot;
            if (read_enable) result_slot <= read_slot;
        end
    end
    assign data_out = slot_data[result_slot];

    genvar slot, lane;
    generate
        for (slot=0; slot<2; slot=slot+1) begin: slots
            wire is_reader = (read_slot == slot);
            wire bank_enable = !reset && (is_reader ? read_enable : write_enable);
            wire [$clog2(DEPTH)-1:0] address = is_reader ? read_addr : write_addr;
            for (lane=0; lane<WIDTH/BANK_WIDTH; lane=lane+1) begin: lanes
                CollectorDffBank #(.DEPTH(DEPTH), .WIDTH(BANK_WIDTH)) bank (
                    .clock(clock), .enable(bank_enable), .write(!is_reader),
                    .address(address),
                    .data_in(data_in[lane*BANK_WIDTH +: BANK_WIDTH]),
                    .data_out(slot_data[slot][lane*BANK_WIDTH +: BANK_WIDTH])
                );
            end
        end
    endgenerate
endmodule
