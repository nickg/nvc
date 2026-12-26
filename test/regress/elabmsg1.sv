// Elaboration system tasks, 1800-2023 section 20.11
module sub #(parameter int W = 8, parameter NAME = "none") ();
  localparam logic [11:0] MASK = W * 3;
  localparam real SCALE = W / 4.0;

  if (W > 16)
    $error("must not be printed: %0d", W);
  else if (W > 8)
    $warning("W=%0d is large", W);
  else begin : g_ok
    $info("W=%0d mask=%h bin=%b name=%s scale=%.2f in %m", W, MASK,
          MASK[3:0], NAME, SCALE);
  end
endmodule

module elabmsg1;
  parameter signed [7:0] NEG = -8'sd128;
  localparam logic [99:0] BIG = 100'd1 << 90;
  localparam logic [3:0] UNK = 4'b1x0z;

  sub #(.W(4), .NAME("abc")) u0 ();
  sub #(.W(12)) u1 ();

  $info("neg=%d,%0d,%5d,%-5d| big=%0d unk=%b,%h,%0d 100%%", NEG, NEG, NEG + 1,
        NEG, BIG, UNK, UNK, UNK);
  $info("two ", "strings ", $sformatf("<%0d>", $clog2(100)));
  $info;

  for (genvar i = 0; i < 2; i++) begin : g
    $info("index %0d of %m", i);
  end

  initial begin
    $display("PASSED");
    $finish;
  end
endmodule
