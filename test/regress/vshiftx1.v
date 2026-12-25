module vshiftx1;
  reg        [3:0]  a, y;
  reg signed [3:0]  s;
  reg        [7:0]  sh;
  reg        [63:0] d;
  reg signed [63:0] ds;
  reg        [99:0] w, wy;
  reg signed [99:0] ws;
  reg        [8:0]  n9;
  reg        [2:0]  n3;
  reg        [99:0] n100;
  reg               din;
  integer           i, j;

  task check (input integer id, input [99:0] value, input [99:0] expect);
    if (value !== expect) begin
      $display("FAILED %0d: %b != %b", id, value, expect);
      $finish;
    end
  endtask

  initial begin
    // The other bits are not affected by an X or Z in the left operand
    a = 4'b10xz;
    y = a << 1;
    check(1, y, 4'b0xz0);
    y = a >> 1;
    check(2, y, 4'b010x);
    y = a >> 3;
    check(3, y, 4'b0001);
    y = a <<< 3;
    check(4, y, 4'bz000);
    y = a << 4;
    check(5, y, 4'b0000);

    // An arithmetic shift copies an unknown sign bit
    s = 4'b10x1;
    s = s >>> 1;
    check(6, s, {96'hffffffffffffffffffffffff, 4'b110x});
    s = 4'bx101;
    s = s >>> 2;
    check(7, s[3:0], 4'bxxx1);

    // Everything is unknown if the shift amount is
    a = 4'b0110;
    n3 = 3'b00x;
    y = a << n3;
    check(8, y, 4'bxxxx);
    y = a >> n3;
    check(9, y, 4'bxxxx);

    // Also when the unknown bit does not fit in the left operand
    n9 = 9'bx00000001;
    y = a << n9;
    check(10, y, 4'bxxxx);
    n9 = 9'bz00000001;
    s = 4'sb0110;
    s = s >>> n9;
    check(11, s[3:0], 4'bxxxx);

    // Shift register written with shift operators
    sh = 8'bx;
    din = 1;
    for (i = 0; i < 8; i = i + 1)
      sh = (sh << 1) | din;
    check(12, sh, 8'hff);

    // Shift out of range
    n9 = 9'd256;
    d = {64{1'b1}};
    d = d << n9;
    check(13, d, 0);
    d = {64{1'b1}};
    d = d >> 64;
    check(14, d, 0);
    for (j = 0; j < 300; j = j + 1) begin  // Also in compiled code
      ds = -64'sd5;
      ds = ds >>> (64 + j);
      check(15, ds[63:0], {64{1'b1}});
      s = 4'b1000;
      s = s >>> (j + 4);
      check(16, s[3:0], 4'b1111);
    end

    // Vectors longer than 64 bits
    w = 0;
    w[70] = 1'bx;
    w[66] = 1'bz;
    w[3] = 1'b1;
    wy = w >> 3;
    check(17, wy, {32'b0, 1'bx, 3'b0, 1'bz, 62'b0, 1'b1});
    wy = w << 2;
    check(18, wy, {27'b0, 1'bx, 3'b0, 1'bz, 62'b0, 1'b1, 5'b0});
    ws = 0;
    ws[99] = 1'bx;
    ws[0] = 1'b1;
    ws = ws >>> 1;
    check(19, ws, {2'bxx, 98'b0});
    n100 = 0;
    n100[99] = 1'bx;
    wy = w << n100;
    check(20, wy, {100{1'bx}});
    wy = w >> n100;
    check(21, wy, {100{1'bx}});
    ws = 1;
    ws = ws >>> n100;
    check(22, ws, {100{1'bx}});

    $display("PASSED");
    $finish;
  end
endmodule
