module vsign2;
  typedef logic signed [7:0] s8_t;
  typedef enum int { NEG = -7, ZERO = 0 } enum_t;
  typedef struct packed { logic signed [3:0] m; logic [3:0] n; } pair_t;

  parameter signed [3:0] PS = -2;
  localparam s8_t        LT = -4;

  s8_t         a = -3;
  enum_t       e = NEG;
  pair_t       p;
  logic [7:0]  x, y;
  logic [15:0] u;
  int          i;
  real         r;

  function automatic s8_t copy(input s8_t v);
    return v;
  endfunction

  function automatic logic [15:0] sum(input logic [7:0] v, w);
    return v + w;
  endfunction

  task automatic check(input int id, input int value, input int expect);
    if (value !== expect) begin
      $display("FAILED %0d: %0d != %0d", id, value, expect);
      $finish;
    end
  endtask

  initial begin
    // The sign comes from the typedef or enum
    check(1, a < 0, 1);
    check(2, a, -3);
    check(3, LT < 0, 1);
    check(4, PS + a, -5);
    check(5, e < 0, 1);
    check(6, NEG < 0, 1);
    check(7, copy(-3) + 0, -3);
    p = 8'hf0;
    check(8, p.m + 0, -1);
    check(9, 6'(a) + 0, -3);

    // Return value is evaluated with the width of the function
    x = 200;
    y = 100;
    check(10, sum(x, y), 300);

    // Operator assignment is the same as a = a op b
    u = 0;
    u += x + y;
    check(11, u, 300);
    u = 1000;
    u -= 8'd1;
    check(12, u, 999);
    u /= 3;
    check(13, u, 333);
    i = -7;
    i /= 2;
    check(14, i, -3);
    i += a;
    check(15, i, -6);
    u = 5;
    u += a;                     // Unsigned expression
    check(16, u, 258);
    x = 8'h80;
    x >>>= 1;                   // Logical shift as X is unsigned
    check(17, x, 8'h40);
    x = 1;
    x <<= 9'h101;
    check(18, x, 0);
    i = -8;
    i >>>= 1;
    check(19, i, -4);
    r = 3.0;
    r -= 1;
    r *= 5;
    r /= 4;
    check(20, r == 2.5, 1);
    i = 7;
    i *= 1.5;                   // Rounded to 11
    check(21, i, 11);

    $display("PASSED");
    $finish;
  end
endmodule
