// One B-stream staging pair for the 2x2x64 array. Each SRAM word carries
// eight FP16 elements. All 16 slices in a slot share an address and enables.
module StreamSlotPair #(
    parameter DEPTH = 32,
    localparam ADDR_BITS = $clog2(DEPTH)
)(
    input  logic clock, active_slot, issue, fill,
    input  logic [ADDR_BITS-1:0] read_addr, write_addr,
    input  logic [2047:0] write_data,
    output logic [2047:0] read_data
);
    wire [2047:0] q [2];
    wire [1:0] ceb, web;
    wire [11:0] addresses;
    StreamSlotControl #(.DEPTH(DEPTH)) control (
        .clock, .active_slot, .issue, .fill, .read_addr, .write_addr,
        .q0(q[0]), .q1(q[1]), .read_data, .ceb, .web, .addresses
    );
    for (genvar slot = 0; slot < 2; slot++) begin : slots
        for (genvar slice = 0; slice < 16; slice++) begin : slices
            // Infer one synchronous single-port bank per slice.
            logic [127:0] bank [0:63];
            logic [127:0] data;
            wire [5:0] address = addresses[slot*6 +: 6];
            always_ff @(posedge clock) begin
                if (!ceb[slot]) begin
                    if (!web[slot]) bank[address] <= write_data[slice*128 +: 128];
                    else data <= bank[address];
                end
            end
            assign q[slot][slice*128 +: 128] = data;
        end
    end
endmodule

// Select the bank that accepted the last read request.
module StreamSlotControl #(
    parameter DEPTH = 32,
    localparam ADDR_BITS = $clog2(DEPTH)
)(
    input  logic clock, active_slot, issue, fill,
    input  logic [ADDR_BITS-1:0] read_addr, write_addr,
    input  logic [2047:0] q0, q1,
    output logic [2047:0] read_data,
    output logic [1:0] ceb, web,
    output logic [11:0] addresses
);
    logic selected;
    always_ff @(posedge clock)
        if (issue) selected <= active_slot;
    assign read_data = selected ? q1 : q0;
    for (genvar slot = 0; slot < 2; slot++) begin : decode
        wire reading = active_slot == slot;
        assign web[slot] = reading;
        assign ceb[slot] = !(reading ? issue : fill);
        assign addresses[slot*6 +: 6] = reading ? read_addr : write_addr;
    end
endmodule
