// Unsigned K=16 dot product plus C, modulo 2^32. One full-vector input
// port and one registered output. All contexts freeze on output stalls.
// Q bits of each B element are processed MSB first. A stays parallel.
// Parameter sweep: Q in {1,2,4,8}, 1 <= LANES <= 8/Q, powers of two.
// PARALLEL=1 is the direct-multiply reference (Q=8, LANES=1).
module SerialDot #(
    parameter integer Q = 1,
    parameter integer LANES = 1,
    parameter integer PARALLEL = 0
) (
    input wire clk, reset,
    input wire in_valid,
    output wire in_ready,
    input wire [127:0] a, b,
    input wire [31:0] c,
    output reg out_valid,
    input wire out_ready,
    output reg [31:0] result
);
    localparam integer STEPS = 8 / Q;
    localparam integer CW = STEPS == 1 ? 1 : $clog2(STEPS);
    localparam integer IW = LANES == 1 ? 1 : $clog2(LANES);
    // The maximum unbiased dot is 16 * 255^2 < 2^20.
    function automatic [19:0] digit_dot(input [127:0] x, input [127:0] y);
        integer i, j;
        reg [19:0] v;
        begin
            v = 0;
            for (i = 0; i < 16; i = i + 1) begin
                if (PARALLEL != 0)
                    v = v + x[8*i +: 8] * y[8*i +: 8];
                else
                    for (j = 0; j < Q; j = j + 1)
                        v = v + (y[8*i+8-Q+j] ? ({12'b0, x[8*i +: 8]} << j) : 20'b0);
            end
            digit_dot = v;
        end
    endfunction

    reg [IW-1:0] next_lane;
    wire advance = !out_valid || out_ready;
    wire [LANES-1:0] idle, finish;
    wire [31:0] value [0:LANES-1];
    assign in_ready = !reset && advance && idle[next_lane];
    wire accept = in_valid && in_ready;

    for (genvar g = 0; g < LANES; g = g + 1) begin : lane
        reg [CW-1:0] left;
        reg [127:0] saved_a, saved_b;
        reg [31:0] bias;
        reg [19:0] partial;
        assign idle[g] = (left == 0);
        wire start = accept && next_lane == g;
        wire [19:0] term = digit_dot(idle[g] ? a : saved_a, idle[g] ? b : saved_b);
        wire [19:0] total = idle[g] ? term : ((partial << Q) + term);
        assign finish[g] = (STEPS == 1) ? start : (left == 1);
        assign value[g] = {12'b0, total} + ((STEPS == 1) ? c : bias);

        always @(posedge clk) begin
            if (reset)
                left <= 0;
            else if (advance) begin
                if (start) begin
                    left <= CW'(STEPS-1);
                    saved_a <= a;
                    bias <= c;
                end else if (!idle[g])
                    left <= left - 1'b1;
                if (start || !idle[g]) begin
                    // Each group reads the high Q bits of all 16 bytes.
                    // Bits crossing a byte boundary cannot reach a consumed
                    // position before the last step of this operation.
                    saved_b <= (idle[g] ? b : saved_b) << Q;
                    partial <= total;
                end
            end
        end
    end

    // One acceptance per edge and equal service times guarantee that at
    // most one context finishes per edge, in original acceptance order.
    integer l;
    always @(posedge clk) begin
        if (reset) begin
            next_lane <= 0;
            out_valid <= 0;
        end else if (advance) begin
            if (accept && LANES > 1)
                next_lane <= next_lane + 1'b1;
            out_valid <= |finish;
            for (l = 0; l < LANES; l = l + 1)
                if (finish[l])
                    result <= value[l];
        end
    end
endmodule
