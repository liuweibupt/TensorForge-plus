// One synchronous 1RW bank with a registered read result. The controller
// supplies in-range addresses. A write or disabled cycle holds the output.
module CollectorDffBank #(
    parameter integer DEPTH = 16,
    parameter integer WIDTH = 64
) (
    input  wire                    clock,
    input  wire                    enable,
    input  wire                    write,
    input  wire [$clog2(DEPTH)-1:0] address,
    input  wire [WIDTH-1:0]         data_in,
    output reg  [WIDTH-1:0]         data_out
);
    reg [WIDTH-1:0] words [0:DEPTH-1];

    always @(posedge clock) begin
        if (enable) begin
            if (write)
                words[address] <= data_in;
            else
                data_out <= words[address];
        end
    end
endmodule
