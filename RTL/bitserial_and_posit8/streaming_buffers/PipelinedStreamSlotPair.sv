// Accept one issue and one refill every cycle. Both reach the SRAMs one
// cycle later than in StreamSlotPair. A read becomes valid after that edge.
module PipelinedStreamSlotPair #(
    parameter DEPTH = 32,
    localparam ADDR_BITS = $clog2(DEPTH)
)(
    input logic clock, active_slot, issue, fill,
    input logic [ADDR_BITS-1:0] read_addr, write_addr,
    input logic [2047:0] write_data,
    output wire [2047:0] read_data
);
    logic active_q, issue_q, fill_q;
    logic [ADDR_BITS-1:0] read_addr_q, write_addr_q;
    logic [2047:0] write_data_q;
    always_ff @(posedge clock) begin
        issue_q <= issue;
        fill_q <= fill;
        if (issue || fill) active_q <= active_slot;
        if (issue) read_addr_q <= read_addr;
        if (fill) begin
            write_addr_q <= write_addr;
            write_data_q <= write_data;
        end
    end
    StreamSlotPair #(.DEPTH(DEPTH)) slots (
        .clock, .active_slot(active_q), .issue(issue_q), .fill(fill_q),
        .read_addr(read_addr_q), .write_addr(write_addr_q),
        .write_data(write_data_q), .read_data
    );
endmodule
