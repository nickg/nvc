// Bit vector system functions, 1800-2023 section 20.9
module bitfunc1;
  reg [7:0] v;
  reg [99:0] w;
  integer k, errors;
  localparam C1 = $countones(12'hf0f);
  localparam O1 = $onehot(4'b0100);
  localparam O2 = $onehot0(4'b0110);
  localparam C2 = $countbits(8'b01xz_1100, 1'b1, 1'bx);
  wire any1;
  wire [1:0] pair;
  assign any1 = $onehot(v);
  assign pair = {$onehot(v), $onehot0(v)};

  task check(input ok, input integer n);
    if (ok !== 1'b1) begin
      $display("FAILED %0d", n);
      errors = errors + 1;
    end
  endtask

  initial begin
    errors = 0;
    check(C1 == 8 && O1 === 1 && O2 === 0 && C2 == 4, 1);
    v = 8'b0110_0010;
    #1;
    check($countones(v) == 3 && !$onehot(v) && $onehot0(8'd0), 2);
    check(any1 === 0 && pair === 2'b00, 3);
    v = 8'b0001_0000;
    #1;
    check($onehot(v) === 1 && $onehot0(v) === 1 && any1 === 1, 4);
    check(pair === 2'b11, 5);
    v = 0;
    #1;
    check($onehot(v) === 0 && $onehot0(v) === 1 && pair === 2'b01, 6);
    // Unknown bits do not count as one
    v = 8'b1xz0_0000;
    #1;
    check($onehot(v) === 1 && $onehot0(v) === 1 && $countones(v) === 1, 7);
    check($countbits(v, 1'bx) == 1 && $countbits(v, 1'bz) == 1
          && $countbits(v, 1'b0) == 5 && $countbits(v, 1'bx, 1'bz) == 2
          && $countbits(v, 1'b1, 1'b1) == 1, 8);
    for (k = 0; k < 100; k = k + 1) begin
      w = 100'd1 << k;
      check($onehot(w) && $onehot0(w) && $countones(w) == 1, 100 + k);
      w[(k + 37) % 100] = 1;
      check(!$onehot(w) && !$onehot0(w) && $countones(w) == 2, 200 + k);
    end
    if (errors == 0)
      $display("PASSED");
    $finish;
  end
endmodule
