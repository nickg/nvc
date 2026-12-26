// An error reported by an elaboration system task stops the simulation
module sub #(parameter int W = 8) ();
  if (W < 1 || W > 64)
    $error("W is %0d but must be from 1 to 64", W);
  if (W % 8 != 0) begin : g_check
    $fatal(1, "W is %0d but must be a multiple of 8", W);
  end
endmodule

module elabmsg2;
  sub #(.W(8)) u0 ();
  sub #(.W(12)) u1 ();
  sub #(.W(72)) u2 ();
  wire [3:0] n;
  if (1) begin : g_bad
    $error("not constant %d", n);
  end

  initial $display("FAILED");
endmodule
