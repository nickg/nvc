module vcond1;
  integer      calls;
  integer      r;
  reg          c;
  reg  [7:0]   v;
  reg  [99:0]  w;
  real         x;

  function automatic integer fact(input integer n);
    fact = n <= 1 ? 1 : n * fact(n - 1);
  endfunction

  function automatic integer fib(input integer n);
    fib = n < 2 ? n : fib(n - 1) + fib(n - 2);
  endfunction

  function integer count(input integer n);
    begin
      calls = calls + 1;
      count = n;
    end
  endfunction

  function [99:0] wide(input [99:0] n);
    begin
      calls = calls + 1;
      wide = n;
    end
  endfunction

  task check(input integer id, input [99:0] value, input [99:0] want);
    if (value !== want) begin
      $display("FAILED %0d: %b != %b", id, value, want);
      $finish;
    end
  endtask

  initial begin
    // Only the selected arm is evaluated
    check(1, fact(6), 720);
    check(2, fib(20), 6765);

    calls = 0;
    c = 1;
    r = c ? count(1) : count(2);
    check(3, r, 1);
    check(4, calls, 1);
    c = 0;
    r = c ? count(1) : count(2);
    check(5, r, 2);
    check(6, calls, 2);
    r = c ? count(1) : 5;
    check(7, r, 5);
    check(8, calls, 2);

    // Both arms are evaluated and merged if the condition is unknown
    c = 1'bx;
    v = c ? count(8'b0011) : count(8'b0101);
    check(9, v, 8'b00000xx1);
    check(10, calls, 4);

    // Multiple bit condition is true if any bit is one
    v = 8'b1x00;
    r = v ? count(1) : count(2);
    check(11, r, 1);
    check(12, calls, 5);

    // Inside a concatenation, nested, and with other types
    c = 1;
    v = c ? {4'h1, wide(3) == 3 ? 4'h7 : 4'h8} : {count(4), 1'b1};
    check(13, v, 8'h17);
    check(14, calls, 6);
    w = c ? wide(~100'b0) : wide(0);
    check(15, w, ~100'b0);
    check(16, calls, 7);
    x = c ? 1.5 : count(1);
    if (x != 1.5) check(17, 0, 1);
    x = !c ? 1.5 : count(1);
    if (x != 1.0) check(18, 0, 1);
    check(19, calls, 8);

    $display("PASSED");
    $finish;
  end
endmodule
