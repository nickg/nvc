module vedge1;
  reg  [3:0] a;
  reg  [0:3] b;
  reg  [7:0] mem [0:1];
  wire [1:0] w = a[1:0];
  integer    na, nb, nneg, nbit, npart, nmem, nw, nout;

  always @(posedge a) na = na + 1;
  always @(posedge b) nb = nb + 1;
  always @(negedge a) nneg = nneg + 1;
  always @(posedge a[2]) nbit = nbit + 1;
  always @(posedge a[3:1]) npart = npart + 1;
  always @(posedge mem[1]) nmem = nmem + 1;
  always @(posedge w) nw = nw + 1;
  always @(posedge a[7]) nout = nout + 1;    // Never triggers

  task check (input integer id, input integer value, input integer expect);
    if (value !== expect) begin
      $display("FAILED %0d: %0d != %0d", id, value, expect);
      $finish;
    end
  endtask

  initial begin
    a = 0;
    b = 0;
    mem[0] = 0;
    mem[1] = 0;
    #1;
    na = 0; nb = 0; nneg = 0; nbit = 0; npart = 0; nmem = 0; nw = 0;
    nout = 0;

    // Only the most significant bit rises
    a = 4'b1000;
    b = 4'b1000;
    mem[1] = 8'h80;
    #1;
    check(1, na, 0);
    check(2, nb, 0);
    check(3, npart, 0);
    check(4, nmem, 0);

    // Only the least significant bit rises
    a = 4'b1001;
    b = 4'b1001;
    mem[1] = 8'h81;
    #1;
    check(5, na, 1);
    check(6, nb, 1);
    check(7, nneg, 0);
    check(8, nmem, 1);
    check(9, nw, 1);

    // The most significant bit falls, the least significant bit does not
    a = 4'b0001;
    #1;
    check(10, na, 1);
    check(11, nneg, 0);

    // Bit 1 is the least significant bit of a[3:1]
    a = 4'b0010;
    #1;
    check(12, nneg, 1);
    check(13, npart, 1);
    check(14, nbit, 0);

    a = 4'b0110;
    #1;
    check(15, nbit, 1);
    check(16, npart, 1);
    check(17, na, 1);

    // An edge to or from X or Z of the least significant bit
    a = 4'b0000;
    #1;
    a = 4'b000x;
    #1;
    check(18, na, 2);
    a = 4'b0001;
    #1;
    check(19, na, 3);
    check(20, nout, 0);

    $display("PASSED");
    $finish;
  end
endmodule
