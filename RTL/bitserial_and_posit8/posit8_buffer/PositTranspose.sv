// Q*LANES=8. Each accepted beat holds a Q-bit slice of all 32 words
// for each of LANES dots. Same protocol and math as PositDot, but the
// completed batch and the next batch occupy one LANES x LANES store.
module PositTranspose #(
    parameter integer Q = 1,
    parameter integer LANES = 8
) (
    input wire clk, reset,
    input wire in_valid,
    output wire in_ready,
    input wire [16*Q*LANES-1:0] a, b,
    output wire out_valid,
    input wire out_ready,
    output wire [7:0] result
);
    localparam integer CHUNK = 32*Q;
    reg [7:0] valid;
    reg vertical;
    reg [LANES-1:0] write_pos, issue;
    wire advance = !out_valid || out_ready;
    assign out_valid = valid[7];
    assign in_ready = advance && !reset;
    wire accept = in_ready && in_valid;
    always @(posedge clk) begin
        if (reset) begin
            valid <= 0;
            write_pos <= 1;
            issue <= 0;
            vertical <= 0;
        end else if (advance) begin
            valid <= {valid[6:0], |issue};
            issue <= issue << 1;
            if (accept) begin
                write_pos <= {write_pos[LANES-2:0], write_pos[LANES-1]};
                if (write_pos[LANES-1]) begin
                    vertical <= !vertical;
                    issue <= 1;
                end
            end
        end
    end

    wire [CHUNK-1:0] slice [0:LANES-1];
    reg [CHUNK-1:0] bank [0:LANES-1][0:LANES-1];
    wire [255:0] words;
    for (genvar i=0; i<LANES; i=i+1) begin : digit
        assign slice[i] = {b[i*16*Q +: 16*Q], a[i*16*Q +: 16*Q]};
        for (genvar j=0; j<LANES; j=j+1) begin : context_cell
            // Read the old row (or column) before replacing it. If input
            // pauses, writes fall behind issues. Backpressure freezes both.
            always @(posedge clk)
                if (accept && (vertical ? write_pos[j] : write_pos[i]))
                    bank[i][j] <= vertical ? slice[i] : slice[j];
        end
        reg [CHUNK-1:0] selected;
        always @* begin
            selected = 0;
            for (integer k=0; k<LANES; k=k+1) begin
                selected = selected | (bank[i][k] & {CHUNK{issue[k] && vertical}})
                                    | (bank[k][i] & {CHUNK{issue[k] && !vertical}});
            end
        end
        for (genvar w=0; w<32; w=w+1) begin : word_slice
            assign words[8*w + 8-(i+1)*Q +: Q] = selected[Q*w +: Q];
        end
    end
    Posit8Math math(.clk(clk), .advance(advance), .a(words[127:0]),
                    .b(words[255:128]), .result(result));
endmodule
