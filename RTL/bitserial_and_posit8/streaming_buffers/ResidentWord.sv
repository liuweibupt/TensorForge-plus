// An operand fragment remains visible until the inactive slot is refilled.
module ResidentWord #(parameter WIDTH=128) (
    input wire clock, fill,
    input wire [WIDTH-1:0] data,
    output reg [WIDTH-1:0] q
);
    always @(posedge clock)
        if (fill) q <= data;
endmodule

module WordPair #(parameter WIDTH=128) (
    input wire clock, fill, issue, active,
    input wire [WIDTH-1:0] data,
    output wire [WIDTH-1:0] q
);
    reg selected;
    wire [WIDTH-1:0] q0, q1;
    ResidentWord #(WIDTH) slot0(clock, fill && active, data, q0);
    ResidentWord #(WIDTH) slot1(clock, fill && !active, data, q1);
    always @(posedge clock)
        if (issue) selected <= active;
    assign q = selected ? q1 : q0;
endmodule
