// Constant indexes which are expressions of a genvar are part of the
// longest static prefix

module lanes (input logic [31:0] a, output logic [31:0] up, down,
              output logic [0:31] rev, output logic [3:0] inv,
              output logic [4:0] chain);
  for (genvar c = 0; c < 4; c++) begin : g
    assign up[8*c +: 8] = a[8*c +: 8];
    assign down[8*c + 7 -: 8] = a[31 - 8*c -: 8];
    assign rev[8*c +: 8] = a[8*c +: 8];
    assign inv[3 - c] = a[c];
    assign chain[c + 1] = ~chain[c];
  end
  assign chain[0] = 1'b1;
endmodule

module byte_inv (input logic [7:0] i, output logic [7:0] o);
  assign o = ~i;
endmodule

module nested (input logic [31:0] a, output wire [31:0] y, z);
  for (genvar i = 0; i < 2; i++) begin : g
    for (genvar j = 0; j < 2; j++) begin : h
      localparam int K = 2*i + j;
      assign y[(2*i + j)*8 +: 8] = a[(3 - K)*8 +: 8];
      byte_inv u (.i(a[8*(2*i + j) +: 8]), .o(z[8*(2*i + j) +: 8]));
    end
  end
endmodule

module arrays (input logic [15:0] a, output logic [15:0] y);
  logic [3:0] m [1:4];
  logic [3:0][3:0] p;
  logic [1:0][7:0] s;
  for (genvar i = 0; i < 4; i++) begin : g
    assign m[i + 1] = a[4*i +: 4];
    assign p[3 - i] = m[i + 1];
  end
  for (genvar i = 0; i < 2; i++) begin : h
    assign s[1 - i][7:4] = p[2*i];
    assign s[1 - i][3:0] = p[2*i + 1];
  end
  assign y = s;
endmodule

module params #(parameter W = 4) (input logic [15:0] a, output logic [15:0] y);
  typedef enum int { FIRST, SECOND } pos_t;
  localparam logic [1:0][3:0] BASE = 8'hc8;
  function automatic int base(int n);
    return n * W;
  endfunction
  assign y[W-1] = a[W-1];
  assign y[W-2:FIRST] = a[W-2:0];
  assign y[base(SECOND) +: W] = a[base(1) +: W];
  assign y[BASE[0] + (W > 3 ? 1 : 0)] = a[9];
  assign y[BASE[0]] = a[$clog2(256)];
  assign y[$bits(a) - 5 -: 2] = a[-(-10) +: 2];
  assign y[{2'b11, 2'b00} +: W] = a[BASE[1] +: W];
endmodule

module vindex1;
  logic [31:0] a, local_v;
  wire [31:0]  up, down, n_y, n_z;
  wire [0:31]  rev;
  wire [3:0]   inv;
  wire [4:0]   chain;
  wire [15:0]  arr, par;
  logic [3:0]  outside;
  int          wake = 0, sel, errors = 0;

  lanes  u1 (a, up, down, rev, inv, chain);
  nested u2 (a, n_y, n_z);
  arrays u3 (a[15:0], arr);
  params u4 (a[15:0], par);

  // Read in the module which declares the variable
  for (genvar c = 0; c < 4; c++) begin : g
    assign local_v[8*c +: 8] = a[8*c +: 8];
    assign outside[c - 1] = a[c];        // The first is out of range
  end
  assign outside[3] = 1'b0;

  // Only sensitive to the bits which are selected
  localparam int N = 1;
  always @(a[8*N +: 8]) wake++;

`define CHECK(x, y) if ((x) !== (y)) begin \
  errors++; $display("line %0d: %h /= %h", `__LINE__, x, y); end

  initial begin
    a = 32'h11223344;
    #1;
    `CHECK(up, 32'h11223344)
    `CHECK(down, 32'h44332211)
    `CHECK(rev, 32'h44332211)
    `CHECK(inv, 4'b0010)
    `CHECK(chain, 5'b10101)
    `CHECK(local_v, 32'h11223344)
    `CHECK(n_y, 32'h44332211)
    `CHECK(n_z, 32'heeddccbb)
    `CHECK(arr, 16'h3344)
    `CHECK(par, 16'h3344)
    `CHECK(outside, 4'b0010)
    `CHECK(wake, 1)
    a[7:0] = 8'hff;
    #1;
    `CHECK(up, 32'h112233ff)
    `CHECK(local_v, 32'h112233ff)
    `CHECK(wake, 1)
    a[15:8] = 8'h00;
    #1;
    `CHECK(wake, 2)

    // Still variable
    sel = 2;
    a[8*sel +: 8] = 8'haa;
    #1;
    `CHECK(up, 32'h11aa00ff)
    `CHECK(a[8*sel + 7 -: 8], 8'haa)

    if (errors == 0) $display("PASSED"); else $display("FAILED");
  end
endmodule
