// Each accepted beat supplies Q high-to-low bits of every word in LANES
// independent K=16 dot products. LANES <= 8/Q. All contexts fill together.
// A single eight-stage pipe consumes the assembled vectors in lane order.
module PositDot #(
    parameter integer Q = 8,
    parameter integer LANES = 1
) (
    input wire clk, reset,
    input wire in_valid,
    output wire in_ready,
    input wire [16*Q*LANES-1:0] a, b,
    output wire out_valid,
    input wire out_ready,
    output wire [7:0] result
);
    localparam integer STEPS = 8/Q;
    localparam integer CW = STEPS == 1 ? 1 : $clog2(STEPS);
    reg [CW-1:0] phase;
    reg [LANES-1:0] pending;
    reg [7:0] valid;
    assign out_valid = valid[7];
    wire advance = !out_valid || out_ready;
    assign in_ready = advance && !reset;
    wire last = in_valid && phase == CW'(STEPS-1);
    always @(posedge clk) begin
        if (reset) begin
            phase <= 0;
            pending <= 0;
            valid <= 0;
        end else if (advance) begin
            if (in_valid) phase <= last ? 0 : phase + 1'b1;
            // A batch takes at least STEPS advancing clocks to fill,
            // so the previous batch has issued by this load edge.
            pending <= last ? {LANES{1'b1}} : pending >> 1;
            valid <= {valid[6:0], pending[0]};
        end
    end

    wire [256*LANES-1:0] batch;
    for (genvar l=0; l<LANES; l=l+1) begin : context_bank
        wire [32*Q-1:0] beat = {b[l*16*Q +: 16*Q], a[l*16*Q +: 16*Q]};
        for (genvar i=0; i<32; i=i+1) begin : element
            wire [Q-1:0] digit = beat[i*Q +: Q];
            if (Q == 8) begin : whole
                assign batch[l*256+8*i +: 8] = digit;
            end else begin : assemble
                reg [7-Q:0] prefix;
                always @(posedge clk)
                    if (in_ready && in_valid && !last)
                        prefix <= (prefix << Q) | {{(8-2*Q){1'b0}}, digit};
                assign batch[l*256+8*i +: 8] = {prefix, digit};
            end
        end
    end
    reg [256*LANES-1:0] queue;
    always @(posedge clk) if (advance) begin
        if (last) queue <= batch;
        else if ((pending >> 1) != 0) queue <= queue >> 256;
    end
    Posit8Math math(.clk(clk), .advance(advance), .a(queue[127:0]),
                    .b(queue[255:128]), .result(result));
endmodule
