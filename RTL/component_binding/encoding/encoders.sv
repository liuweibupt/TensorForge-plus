// Input magnitude is significand * 2**(scale-15), normalized for finite nonzero inputs.
module EncodeMagnitude(input [1:0] mode, input sign_bit, input signed [9:0] scale,
                       input [15:0] significand, input is_zero, is_special,
                       output reg [7:0] code, output reg error);
  reg [7:0] base, magnitude;
  reg [4:0] shift;
  reg fixed_code;
  reg [7:0] endpoint;
  reg [31:0] aligned;
  reg [7:0] truncated;
  always @* begin
    base = 0;
    shift = 15;
    fixed_code = 0;
    endpoint = 0;
    case (mode)
      0: begin // Posit(8,1), positive codes increase monotonically.
        if (scale < -10 || scale >= 10) begin
          fixed_code = 1;
          // At either edge the last exponent bit is missing. The two
          // neighboring finite values differ by a factor of four.
          if (scale < -10)
            endpoint = (scale == -11 && significand >= 16'ha000) ? 2 : 1;
          else
            endpoint = (scale > 11 || (scale == 11 && significand > 16'ha000)) ? 127 : 126;
        end else begin
          // Regime k = floor(scale/2). Each pair gives the encoded base
          // minus the hidden-one weight; scale[0] is the retained exponent.
          // Only k=-5..4 reaches this table.
          case (scale[4:1])
            4'd11: begin shift = 15; base = scale[0] ? 8'd2 : 8'd1; end // k=-5
            4'd12: begin shift = 14; base = scale[0] ? 8'd4 : 8'd2; end // k=-4
            4'd13: begin shift = 13; base = scale[0] ? 8'd8 : 8'd4; end // k=-3
            4'd14: begin shift = 12; base = scale[0] ? 8'd16 : 8'd8; end // k=-2
            4'd15: begin shift = 11; base = scale[0] ? 8'd32 : 8'd16; end // k=-1
            4'd0: begin shift = 11; base = scale[0] ? 8'd64 : 8'd48; end // k=0
            4'd1: begin shift = 12; base = scale[0] ? 8'd96 : 8'd88; end // k=1
            4'd2: begin shift = 13; base = scale[0] ? 8'd112 : 8'd108; end // k=2
            4'd3: begin shift = 14; base = scale[0] ? 8'd120 : 8'd118; end // k=3
            4'd4: begin shift = 15; base = scale[0] ? 8'd124 : 8'd123; end // k=4
            default: begin shift = 15; base = 0; end
          endcase
        end
      end
      1: begin // IEEE-like E4M3 as in CanonicalTermMath.fromFloat.
        if (scale > 7 || scale < -10) begin
          fixed_code = 1;
          endpoint = scale > 7 ? 8'h78 : 0;
        end else if (scale < -6) begin
          shift = 6 - scale; // subnormal ULP = 2**-9
        end else begin
          base = (scale + 6) << 3;
          shift = 12;
        end
      end
      2: begin // signed saturating INT8
        if (scale > 6 || scale < -1) begin
          fixed_code = 1;
          endpoint = scale < -1 ? 0 : (sign_bit ? 128 : 127);
        end else shift = 15 - scale;
      end
      default: fixed_code = 1;
    endcase
    // Shared variant multiplexes the format controls before one shifter and rounder.
    aligned = {significand, 16'd0} >> shift;
    truncated = base + aligned[23:16];
    magnitude = fixed_code ? endpoint : truncated +
        (aligned[15] && ((|aligned[14:0]) || truncated[0]));
    if (mode == 2 && !sign_bit && magnitude[7]) magnitude = 127;
    error = mode == 3 || (mode == 2 && is_special);
    if (mode == 3) code = 0;
    else if (is_special) begin
      case (mode)
        0: code = 8'h80; // NaR
        1: code = 8'h7c; // canonical quiet NaN (upstream merged NaN/Inf)
        default: code = 0;
      endcase
    end else if (is_zero) code = mode == 1 ? {sign_bit, 7'd0} : 0;
    else if (mode == 1) code = {sign_bit, magnitude[6:0]};
    else code = sign_bit ? -magnitude : magnitude;
  end
endmodule

module EncoderStage #(parameter DEDICATED = 0)(
    input clock, reset, valid, input [1:0] mode, input sign_bit,
    input signed [9:0] scale, input [15:0] significand, input is_zero, is_special,
    output reg out_valid, output reg [7:0] code, output reg error);
  wire [8:0] result;
  generate if (DEDICATED) begin : dedicated
    wire [8:0] encoded [0:2];
    genvar i;
    for (i=0; i<3; i=i+1) begin : formats
      EncodeMagnitude encoder(i[1:0], sign_bit, scale, significand, is_zero, is_special,
                              encoded[i][7:0], encoded[i][8]);
    end
    assign result = mode == 3 ? 9'h100 : encoded[mode];
  end else begin : shared_path
    EncodeMagnitude encoder(mode, sign_bit, scale, significand, is_zero, is_special,
                            result[7:0], result[8]);
  end endgenerate
  always @(posedge clock) begin
    out_valid <= !reset && valid;
    if (reset) {error, code} <= 0;
    else if (valid) {error, code} <= result;
  end
endmodule

`define ENCODER_PORTS input clock, reset, valid, input [1:0] mode, input sign_bit, \
    input signed [9:0] scale, input [15:0] significand, input is_zero, is_special, \
    output out_valid, output [7:0] code, output error
module EncoderShared(`ENCODER_PORTS);
  EncoderStage #(.DEDICATED(0)) stage(.*);
endmodule
module EncoderDedicated(`ENCODER_PORTS);
  EncoderStage #(.DEDICATED(1)) stage(.*);
endmodule
`undef ENCODER_PORTS
