module always1;
  logic a, b, clk;

  always_comb begin             // Error
    #1 a = b;
  end

  always_latch if (clk) begin   // Error
    @(posedge clk);
    a = b;
  end

  always_comb a = #1 b;         // Error

  always_comb begin             // Error
    case (b)
      1: wait (clk) a = 1;
    endcase
  end

  always_ff @(posedge clk) a <= #1 b;  // OK
  always_comb a = b;                   // OK
endmodule
