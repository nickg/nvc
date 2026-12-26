// An output port which is a variable drives the net it is connected to:
// x until it is written, and resolved with the other drivers of the net

module tristate #(parameter logic [3:0] V = 0) (input logic en,
                                                output logic [3:0] d);
  always_comb if (en) d = V; else d = 4'bz;
endmodule

module flop (input logic clk, output logic [3:0] q);
  always_ff @(posedge clk) q[1:0] <= 2'b01;
endmodule

module flop_mid (input logic clk, output [3:0] q);
  flop u (clk, q);
endmodule

module part (output logic [3:0] n);
  assign n[1:0] = 2'b10;
endmodule

module undriven (output [3:0] w, output logic [3:0] v,
                 output logic [3:0] i = 4'h3,
                 output wire logic [3:0] n, m, output logic [3:0] o);
endmodule

module voutvar1;
  logic       e1 = 0, e2 = 0, clk = 0;
  wire [3:0]  bus, q, qm, p, w, v, i, n, m, o;
  wire [7:0]  s;
  int         errors = 0;

  tristate #(5)  t1 (e1, bus);
  tristate #(10) t2 (e2, bus);
  flop     f1 (clk, q);
  flop     f3 (clk, s[7:4]);
  flop_mid f4 (clk, qm);
  part     p1 (p);
  undriven u1 (w, v, i, n, m, o);

`define CHECK(x, y) if ((x) !== (y)) begin \
  errors++; $display("line %0d: %b /= %b", `__LINE__, x, y); end

  initial begin
    #1;
    `CHECK(bus, 4'bzzzz)
    `CHECK(q, 4'bxxxx)
    `CHECK(f1.q, 4'bxxxx)
    `CHECK(s, 8'bxxxxzzzz)
    `CHECK(qm, 4'bxxxx)
    `CHECK(p, 4'bxx10)
    `CHECK(w, 4'bzzzz)
    `CHECK(v, 4'bxxxx)
    `CHECK(i, 4'b0011)
    `CHECK(n, 4'bzzzz)
    `CHECK(m, 4'bzzzz)
    `CHECK(o, 4'bxxxx)
    clk = 1;
    e1 = 1;
    #1;
    `CHECK(bus, 4'b0101)
    `CHECK(q, 4'bxx01)
    `CHECK(s, 8'bxx01zzzz)
    `CHECK(qm, 4'bxx01)
    e2 = 1;
    #1 `CHECK(bus, 4'bxxxx)
    e1 = 0;
    #1 `CHECK(bus, 4'b1010)
    e2 = 0;
    #1 `CHECK(bus, 4'bzzzz)
    if (errors == 0) $display("PASSED"); else $display("FAILED");
  end
endmodule
