module vsign1_sub (
    input  [15:0]       i,
    output signed [3:0] o,
    output [15:0]       oi );
  reg signed [7:0] s;
  assign o = -3;
  assign oi = i;
  initial s = -5;
endmodule

module vsign1;
  reg signed [7:0]   s8;
  reg        [7:0]   u8, a, b;
  reg signed [15:0]  s16;
  reg        [15:0]  u16;
  reg                c;
  integer            i, n1, n2;

  wire signed [7:0]  o;
  wire        [15:0] oi;
  wire        [15:0] uw = s8;

  vsign1_sub u (s8, o, oi);

  localparam              CL = $clog2(5) - 4;
  localparam       [15:0] LP = -8'sd1;
  localparam signed [7:0] M4 = -4;

  reg [8:0] init = 8'd200 + 8'd100;

  function signed [7:0] neg (input signed [7:0] x);
    neg = -x;
  endfunction

  function [15:0] id16 (input [15:0] x);
    id16 = x;
  endfunction

  task copy16 (input [15:0] x);
    u16 = x;
  endtask

  task check (input integer id, input integer value, input integer expect);
    if (value !== expect) begin
      $display("FAILED %0d: %0d != %0d", id, value, expect);
      $finish;
    end
  endtask

  initial begin
    s8 = -3;
    u8 = 8'h80;
    a = 200;
    b = 100;
    c = 1;
    #1;

    // Result of a signed function
    i = neg(5) + 0;
    check(1, i, -5);
    check(2, neg(5) < 0, 1);
    u16 = 16'd0 | neg(3);        // Unsigned expression
    check(3, u16, 16'h00fd);

    // Hierarchical reference
    i = u.s;
    check(4, i, -5);
    check(5, u.s < 0, 1);

    // Actual that is narrower than the port
    check(6, oi, 16'hfffd);
    check(7, o, -3);
    check(8, uw, 16'hfffd);

    // Comparisons, logical operators and reductions are unsigned
    s16 = s8 + (s8 < 0);
    check(9, s16, 254);
    s16 = s8 + !s8;
    check(10, s16, 253);
    s16 = s8 + |s8;
    check(11, s16, 254);

    // Integer system functions are signed
    n1 = 0;
    n2 = 0;
    for (i = 0; i < 100; i = i + 1) begin
      if ($random < 0) n1 = n1 + 1;
      if ($random % 10 < 0) n2 = n2 + 1;
    end
    check(12, n1 > 0 && n1 < 100, 1);
    check(13, n2 > 0 && n2 < 100, 1);
    check(14, CL, -1);
    check(15, $rtoi(-1.7) < 0, 1);

    // The context makes the operands of ?: unsigned
    u16 = (c ? s8 : s8) + 16'd0;
    check(16, u16, 16'h00fd);

    // Parameters
    check(17, LP, 16'hffff);
    check(18, s8 > M4, 1);

    // Arguments and initial values are evaluated with the width of the
    // object they are assigned to
    check(19, id16(a + b), 300);
    copy16(a + b);
    check(20, u16, 300);
    check(21, init, 300);
    check(22, id16(s8), 16'hfffd);

    $display("PASSED");
    $finish;
  end
endmodule
