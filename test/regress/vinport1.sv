// An input port connected to a variable does not see the values which a
// process assigns on the way to the final one

module count (input logic s, input logic [3:0] v, output int n = 0, m = 0);
  always @(s) n = n + 1;
  always @(v) m = m + 1;
endmodule

module slave (input logic req, input logic [3:0] addr,
              output logic ack, output logic [3:0] data);
  always_comb begin
    ack  = 0;
    data = 0;
    if (req) begin
      ack  = 1;
      data = ~addr;
    end
  end
endmodule

module flop (input logic clk, d, output logic q);
  always_ff @(posedge clk) q <= d;
endmodule

module vinport1;
  logic       a, s, clk, d0, req;
  logic [7:0] w;
  logic [3:0] addr, last;
  wire        q1, q2, ack;
  wire [3:0]  data;
  wire [31:0] n, m;
  int         errors = 0;

  count c1 (s, w[5:2], n, m);
  slave s1 (req, addr, ack, data);
  flop  f1 (clk, d0, q1);
  flop  f2 (clk, q1, q2);

  always @(a) begin
    s = 1;
    w = 8'hff;
    s = 0;
    w = 8'h00;
  end

  // Never settled if the defaults are visible in the slave
  always_comb begin
    req  = 0;
    addr = 0;
    if (a !== 1'bx) begin
      req  = 1;
      addr = ack ? 4'h3 : 4'h3 ^ data;
    end
    last = data;
  end

`define CHECK(x, y) if ((x) !== (y)) begin \
  errors++; $display("line %0d: %h /= %h", `__LINE__, x, y); end

  initial begin
    clk = 0;
    #1 a = 0;
    #1;
    `CHECK(n, 1)         // From x to 0
    `CHECK(m, 1)
    `CHECK(ack, 1'b1)
    `CHECK(last, 4'hc)
    a = 1;
    #1;
    `CHECK(n, 1)
    `CHECK(m, 1)
    `CHECK(last, 4'hc)
    // The clock and the data go through ports
    d0 = 1; clk = 1;
    #1 clk = 0; d0 = 0;
    `CHECK(q1, 1'b1)
    `CHECK(q2, 1'bx)
    #1 clk = 1;
    #1;
    `CHECK(q1, 1'b0)
    `CHECK(q2, 1'b1)
    if (errors == 0) $display("PASSED"); else $display("FAILED");
  end
endmodule
