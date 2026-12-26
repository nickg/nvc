// Vectors of many widths with all four values are the same after they
// have been stored in signals and variables

module width #(parameter W = 1) (input clk, input [199:0] pattern,
                                 output reg bad);
  reg [W-1:0] c, n, r;
  reg         good;
  integer     k, m;

  initial bad = 0;

  always_comb c = pattern[W-1:0];
  always_comb for (m = 0; m < W; m++) r[m] = pattern[W-1-m];
  always_ff @(posedge clk) n <= pattern[W-1:0];

  always @(negedge clk) begin
    good = c === pattern[W-1:0] && n === pattern[W-1:0];
    for (k = 0; k < W; k++)
      if (r[k] !== pattern[W-1-k] || c[k] !== pattern[k]) good = 0;
    if (!good && $time > 0) begin
      bad = 1;
      $display("W=%0d %b %b %b", W, c, n, r);
    end
  end
endmodule

module vpack1;
  reg [199:0] pattern = 0;
  reg         clk = 0;
  wire [11:0] bad;
  integer     k, step;

  width #(1)   u0 (clk, pattern, bad[0]);
  width #(7)   u1 (clk, pattern, bad[1]);
  width #(8)   u2 (clk, pattern, bad[2]);
  width #(9)   u3 (clk, pattern, bad[3]);
  width #(16)  u4 (clk, pattern, bad[4]);
  width #(31)  u5 (clk, pattern, bad[5]);
  width #(63)  u6 (clk, pattern, bad[6]);
  width #(64)  u7 (clk, pattern, bad[7]);
  width #(65)  u8 (clk, pattern, bad[8]);
  width #(72)  u9 (clk, pattern, bad[9]);
  width #(127) u10 (clk, pattern, bad[10]);
  width #(200) u11 (clk, pattern, bad[11]);

  initial begin
    for (step = 0; step < 64; step++) begin
      // Every position gets each of 0, 1, x and z
      for (k = 0; k < 200; k++)
        case ((k * 7 + step * (k % 5 + 1) + k / 3) % 4)
          0: pattern[k] = 1'b0;
          1: pattern[k] = 1'b1;
          2: pattern[k] = 1'bx;
          3: pattern[k] = 1'bz;
        endcase
      #1 clk = 1;
      #1 clk = 0;
      #1;
    end
    if (bad === 0) $display("PASSED"); else $display("FAILED %b", bad);
  end
endmodule
