module vhierparam1_sub;
  parameter W = 2;
  parameter signed [3:0] S = 2;
  parameter [3:0] U = 1;
  parameter real R = 1.5;
  localparam L = W + 1;
endmodule

module vhierparam1;
  vhierparam1_sub #(8, -1, -1) u1 ();
  vhierparam1_sub #(.S(-3), .W(4), .U(8'hfa), .R(2)) u2 ();
  vhierparam1_sub u3 ();

  wire [7:0] n = u1.U;

  initial begin
    #1;
    // The value has the size and sign of the parameter declaration
    if (u1.S !== 4'hf || u1.S != -1 || $bits(u1.S) != 4)
      $display("FAILED 1 %b", u1.S);
    else if (u1.U !== 8'h0f || n !== 8'h0f)
      $display("FAILED 2 %b %b", u1.U, n);
    else if (u2.S >= 0 || u2.S * 2 != -6)
      $display("FAILED 3 %b", u2.S);
    else if (u2.U !== 4'ha)
      $display("FAILED 4 %b", u2.U);
    else if (u2.R != 2.0 || u3.R != 1.5 || u2.R / 4 != 0.5)
      $display("FAILED 5 %f %f", u2.R, u3.R);
    else if (u1.W !== 8 || u2.L !== 5 || u3.S !== 4'h2)
      $display("FAILED 6 %d %d %d", u1.W, u2.L, u3.S);
    else
      $display("PASSED");
    $finish;
  end
endmodule
