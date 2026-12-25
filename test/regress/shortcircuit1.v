module shortcircuit1;

  localparam real P = 10.0;

  real r = 5.0;
  reg  flag = 1'b0;

  // A real literal on the right of || or && makes the lowering use a
  // short-circuit temporary. The operands are real comparisons, so the
  // result is not a vector and must be converted before it is stored.
  initial begin
    #1;
    if ((flag == 1'b1) || (r < 2.0 || r > 64.0)) begin
      $display("FAILED: r out of range");
      $fatal;
    end

    if (!(r < 2.0 || r > 4.0)) begin
      $display("FAILED: r < 2.0 || r > 4.0");
      $fatal;
    end

    if (!(r > 2.0 && r < 64.0)) begin
      $display("FAILED: r > 2.0 && r < 64.0");
      $fatal;
    end

    if (r > 2.0 && r < 4.0) begin
      $display("FAILED: r > 2.0 && r < 4.0");
      $fatal;
    end

    // Both comparisons fold to the same constant
    if ((flag == 1'b1) || (P < 10.0 || P > 10.0)) begin
      $display("FAILED: P < 10.0 || P > 10.0");
      $fatal;
    end

    if (!(P <= 10.0 && P >= 10.0)) begin
      $display("FAILED: P <= 10.0 && P >= 10.0");
      $fatal;
    end

    $display("PASSED");
    $finish;
  end

endmodule // shortcircuit1
