// Spatial UINT8 dot product, K=16, plus C modulo 2^32. One vector per
// advancing edge. DEPTH counts registered stages including the output.
//   2: pairs of products, remaining reduction + C
//   4: products, sums of four, dot, dot + C
//   8: inputs, products, sums of two/four/eight, dot, low/high halves of + C
module PipelinedDot #(
    parameter integer DEPTH = 2
) (
    input wire clk, reset,
    input wire in_valid,
    output wire in_ready,
    input wire [127:0] a, b,
    input wire [31:0] c,
    output wire out_valid,
    input wire out_ready,
    output reg [31:0] result
);
    reg [DEPTH-1:0] valid;
    assign out_valid = valid[DEPTH-1];
    wire advance = !out_valid || out_ready;
    assign in_ready = !reset && advance;

    // A stalled result freezes the entire pipe. Synchronous reset cancels
    // all outstanding operations, so data registers need no reset.
    always @(posedge clk) begin
        if (reset)
            valid <= 0;
        else if (advance)
            valid <= {valid[DEPTH-2:0], in_valid};
    end

    reg [31:0] bias [0:DEPTH-2];
    always @(posedge clk)
        if (advance && in_valid) bias[0] <= c;
    for (genvar s = 1; s < DEPTH-1; s = s+1) begin : bias_pipe
        always @(posedge clk)
            if (advance && valid[s-1]) bias[s] <= bias[s-1];
    end

    wire [127:0] x, y;
    if (DEPTH == 8) begin : input_stage
        reg [127:0] ax, by;
        always @(posedge clk)
            if (advance && in_valid) {ax, by} <= {a, b};
        assign {x, y} = {ax, by};
    end else begin : input_bypass
        assign {x, y} = {a, b};
    end

    wire [15:0] product [0:15];
    for (genvar i = 0; i < 16; i = i+1) begin : multiply
        wire [15:0] p = x[8*i +: 8] * y[8*i +: 8];
        if (DEPTH == 2) begin : bypass
            assign product[i] = p;
        end else begin : cut
            reg [15:0] saved;
            always @(posedge clk)
                if (advance && (DEPTH == 8 ? valid[0] : in_valid)) saved <= p;
            assign product[i] = saved;
        end
    end

    wire [16:0] pair_sum [0:7];
    for (genvar i = 0; i < 8; i = i+1) begin : pairs
        wire [16:0] sum = product[2*i] + product[2*i+1];
        if (DEPTH == 4) begin : bypass
            assign pair_sum[i] = sum;
        end else begin : cut
            reg [16:0] saved;
            always @(posedge clk)
                if (advance && (DEPTH == 8 ? valid[1] : in_valid)) saved <= sum;
            assign pair_sum[i] = saved;
        end
    end

    wire [17:0] quad_sum [0:3];
    for (genvar i = 0; i < 4; i = i+1) begin : quads
        wire [17:0] sum = pair_sum[2*i] + pair_sum[2*i+1];
        if (DEPTH == 2) begin : bypass
            assign quad_sum[i] = sum;
        end else begin : cut
            reg [17:0] saved;
            always @(posedge clk)
                if (advance && valid[DEPTH == 8 ? 2 : 0]) saved <= sum;
            assign quad_sum[i] = saved;
        end
    end

    wire [18:0] oct_sum [0:1];
    for (genvar i = 0; i < 2; i = i+1) begin : octets
        wire [18:0] sum = quad_sum[2*i] + quad_sum[2*i+1];
        if (DEPTH == 8) begin : cut
            reg [18:0] saved;
            always @(posedge clk)
                if (advance && valid[3]) saved <= sum;
            assign oct_sum[i] = saved;
        end else begin : bypass
            assign oct_sum[i] = sum;
        end
    end

    // 16 * 255^2 fits exactly in 20 unsigned bits.
    wire [19:0] dot = oct_sum[0] + oct_sum[1];
    if (DEPTH == 2) begin : finish_pair
        always @(posedge clk)
            if (advance && valid[0]) result <= bias[0] + {12'b0, dot};
    end else if (DEPTH == 4) begin : finish_quad
        reg [19:0] total;
        always @(posedge clk) begin
            if (advance && valid[1]) total <= dot;
            if (advance && valid[2]) result <= bias[2] + {12'b0, total};
        end
    end else if (DEPTH == 8) begin : finish_split
        reg [19:0] total;
        reg [16:0] low;
        reg [3:0] high;
        always @(posedge clk) begin
            if (advance && valid[4]) total <= dot;
            if (advance && valid[5]) begin
                low <= total[15:0] + bias[5][15:0];
                high <= total[19:16];
            end
            if (advance && valid[6]) begin
                result[15:0] <= low[15:0];
                result[31:16] <= bias[6][31:16] + {12'b0, high} + {15'b0, low[16]};
            end
        end
    end else begin : unsupported_depth
        initial $fatal(1, "DEPTH must be 2, 4 or 8");
    end
endmodule
