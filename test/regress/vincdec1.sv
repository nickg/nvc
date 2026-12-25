module vincdec1;
  int i;
  logic [3:0] n;
  logic [99:0] w;
  real r;
  int count, sum;

  // Generate loop that counts down
  logic [3:0] g;
  for (genvar k = 3; k >= 0; k--) begin : gen
    assign g[k] = (k % 2) == 1;
  end

  initial begin
    i = 5;
    i--;
    if (i !== 4) begin
      $display("FAILED 1: %0d", i);
      $finish;
    end

    i++;
    i++;
    if (i !== 6) begin
      $display("FAILED 2: %0d", i);
      $finish;
    end

    n = 0;
    n--;       // Wraps
    if (n !== 4'hf) begin
      $display("FAILED 3: %h", n);
      $finish;
    end

    w = 100'd1 << 64;
    w--;
    if (w !== {36'd0, {64{1'b1}}}) begin
      $display("FAILED 4: %h", w);
      $finish;
    end
    w++;
    if (w !== 100'd1 << 64) begin
      $display("FAILED 5: %h", w);
      $finish;
    end

    r = 1.5;
    r--;
    if (r != 0.5) begin
      $display("FAILED 6: %f", r);
      $finish;
    end
    r++;
    if (r != 1.5) begin
      $display("FAILED 7: %f", r);
      $finish;
    end

    count = 0;
    sum = 0;
    for (int k = 7; k >= 0; k--) begin
      count++;
      sum = sum * 10 + k;
      if (count > 8) begin
        $display("FAILED 8: loop does not end");
        $finish;
      end
    end
    if (count !== 8 || sum !== 76543210) begin
      $display("FAILED 9: %0d %0d", count, sum);
      $finish;
    end

    for (int k = 3; k > 0; --k)
      count--;
    if (count !== 5) begin
      $display("FAILED 10: %0d", count);
      $finish;
    end

    #1;
    if (g !== 4'b1010) begin
      $display("FAILED 11: %b", g);
      $finish;
    end

    $display("PASSED");
  end
endmodule
