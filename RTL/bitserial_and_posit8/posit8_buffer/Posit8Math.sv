// K=16 Posit(8,1) dot product. Each input byte is sign + magnitude
// (0x80 is NaR). The result uses the two's-complement Posit encoding.
// One rounding after exact reduction. Eight advancing edges from input
// to registered output. The enclosing unit tracks validity and reset.
module Posit8Math (
    input wire clk, advance,
    input wire [127:0] a, b,
    output reg [7:0] result
);
    // Decode the seven magnitude bits. For {E, M}, x = M * 2^(E-16).
    // The most extreme regimes have no exponent or fraction bits left.
    function automatic [9:0] decode(input [6:0] x);
        begin
            casez (x)
                7'b0000000: decode = 10'b0;
                7'b0000001: decode = {5'd0,  5'd16};
                7'b000001?: decode = {4'd1, x[0], 5'd16};
                7'b00001??: decode = {4'd2, x[1], 1'b1, x[0],   3'b0};
                7'b0001???: decode = {4'd3, x[2], 1'b1, x[1:0], 2'b0};
                7'b001????: decode = {4'd4, x[3], 1'b1, x[2:0], 1'b0};
                7'b01?????: decode = {4'd5, x[4], 1'b1, x[3:0]};
                7'b10?????: decode = {4'd6, x[4], 1'b1, x[3:0]};
                7'b110????: decode = {4'd7, x[3], 1'b1, x[2:0], 1'b0};
                7'b1110???: decode = {4'd8, x[2], 1'b1, x[1:0], 2'b0};
                7'b11110??: decode = {4'd9, x[1], 1'b1, x[0],   3'b0};
                7'b111110?: decode = {4'd10, x[0], 5'd16};
                7'b1111110: decode = {5'd22, 5'd16};
                7'b1111111: decode = {5'd24, 5'd16};
                default:    decode = 10'b0;
            endcase
        end
    endfunction

    wire [15:0] nar;
    reg [6:0] invalid;
    reg signed [49:0] term [0:15];
    for (genvar i = 0; i < 16; i = i + 1) begin : lane
        wire [7:0] x = a[8*i +: 8];
        wire [7:0] y = b[8*i +: 8];
        assign nar[i] = (x == 8'h80 || y == 8'h80);
        reg [4:0] ex, ey, mx, my;
        reg neg;
        reg [5:0] shift;
        reg signed [10:0] product;
        wire [9:0] mag = mx * my;
        // The full product has 32 fractional bits. Its low eight bits
        // are always zero since each input is a multiple of 2^-12.
        wire [57:0] aligned = {{47{product[10]}}, product} << shift;
        always @(posedge clk) if (advance) begin
            {ex, mx} <= decode(x[6:0]);                       // S1
            {ey, my} <= decode(y[6:0]);
            neg <= x[7] ^ y[7];
            product <= neg ? -{1'b0, mag} : {1'b0, mag};    // S2
            shift <= {1'b0, ex} + {1'b0, ey};
            term[i] <= 50'(aligned >> 8);                       // S3
        end
    end

    // maxpos^2 = 2^24. Sixteen positive terms need bit 52 plus sign.
    reg signed [51:0] group_sum [0:3];
    reg signed [53:0] total;
    reg [52:0] magnitude;
    reg negative, negative_d;
    for (genvar j = 0; j < 4; j = j + 1) begin : group_reduce
        always @(posedge clk) if (advance)
            group_sum[j] <= 52'(term[4*j]) + 52'(term[4*j+1])
                          + 52'(term[4*j+2]) + 52'(term[4*j+3]); // S4
    end
    always @(posedge clk) if (advance) begin
        invalid <= {invalid[5:0], |nar};
        total <= 54'(group_sum[0]) + 54'(group_sum[1])
               + 54'(group_sum[2]) + 54'(group_sum[3]);          // S5
        magnitude <= total[53] ? -total[52:0] : total[52:0];              // S6
        negative <= total[53];
        negative_d <= negative;
    end

    // Constant positive code values in units of 2^-24. All are even.
    function automatic [36:0] value(input [6:0] code);
        reg [9:0] fields;
        begin
            fields = decode(code);
            value = {24'b0, fields[4:0], 8'b0} << fields[9:5];
        end
    endfunction

    // S7. Bit i is set when the rounded magnitude is at least i+1.
    // Nonzero underflow clamps to minpos. Above maxpos all bits are set.
    // The upper code wins a midpoint tie iff it is even (i is odd).
    reg [126:0] crossed;
    always @(posedge clk) if (advance) crossed[0] <= |magnitude;
    for (genvar k = 1; k < 127; k = k + 1) begin : midpoint
        localparam [36:0] MID = (value(k[6:0]) >> 1) + (value(k[6:0] + 7'd1) >> 1);
        always @(posedge clk) if (advance)
            crossed[k] <= magnitude > {16'b0, MID - {36'b0, k[0]}};
    end

    // S8. Convert the thermometer code to a signed Posit word.
    wire [126:0] onehot = crossed & ~(crossed >> 1);
    integer n;
    reg [7:0] code;
    always @* begin
        code = 0;
        for (n = 0; n < 127; n = n + 1)
            code = code | ({8{onehot[n]}} & (n[7:0] + 8'd1));
    end
    always @(posedge clk) if (advance)
        result <= invalid[6] ? 8'h80 : (negative_d ? -code : code);
endmodule
