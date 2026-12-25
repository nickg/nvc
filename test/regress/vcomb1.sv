module vcomb1;
  typedef enum logic [1:0] { S0, S1, S2 } state_t;
  typedef struct packed { logic v; logic [6:0] d; } pkt_t;
  localparam logic [15:0] TABLE = 16'h8421;
  parameter P = 2;

  state_t      st, nx;
  pkt_t        a, y, y2;
  logic [7:0]  v = 0, en = 8'hff;
  logic [3:0]  n, m, tab, one, dly, dec, idx;
  logic [2:0]  sel = 0, first;
  logic        k = 0, par, asserted;
  logic [7:0]  s;
  int          runs = 0;

  function automatic logic parity(input logic [7:0] x);
    logic r;
    r = 0;
    for (int i = 0; i < 8; i++)
      if (x[i])
        r = !r;
    return r ^ k ^ x[0] ^ x[0];
  endfunction

  function automatic int ones(input logic [7:0] x);
    ones = 0;
    if (x != 0)
      ones = x[0] + ones2(x >> 1);
  endfunction

  function automatic int ones2(input logic [7:0] x);
    if (x == 0)
      return 0;
    return x[0] + ones2(x >> 1);
  endfunction

  // Enumeration literals and case
  always_comb begin
    nx = S0;
    case (st)
      S0: nx = S1;
      S1: nx = S2;
      default: nx = S0;
    endcase
  end

  // Struct members
  always_comb begin
    y = a;
    y.v = ~a.v;
  end

  always @* y2.d = a.d + 1;

  // Loops
  always_comb begin
    n = 0;
    for (int i = 0; i < 8; i++)
      n = n + v[i];
  end

  always_comb begin : while_loop
    int i;
    i = 0;
    m = 0;
    while (i < 8) begin
      if (v[i]) m = m + 1;
      i = i + 1;
    end
    repeat (P) m = m + 1;
  end

  always @* begin : find
    first = 7;
    for (int i = 0; i < 7; i++)
      if (v[i]) begin
        first = i;
        disable find;
      end
  end

  // Functions with return, recursion, and hidden dependencies
  always_comb par = parity(v);
  always_comb dly = ones(v);

  // Index into a constant and selection on the left hand side
  always_comb tab = TABLE[sel[1:0] * 4 +: 4];
  always @* begin
    dec = 0;
    dec[sel[1:0]] = 1;
  end

  // No sensitivities but runs once at time zero
  always_comb begin
    one = P + S1;
    runs++;
  end

  // Assertions and casts
  always_comb begin
    asserted = 0;
    assert (v !== 8'hff) else asserted = 1;
    assert (!k) asserted = asserted; else asserted = 1;
  end

  always_comb s = 8'(v[3:0]) + $signed(en[1:0]);

  task check(input int id, input logic [7:0] value, input logic [7:0] want);
    if (value !== want) begin
      $display("FAILED %0d: %b != %b", id, value, want);
      $finish;
    end
  endtask

  initial begin
    st = S1;
    a = 8'h12;
    v = 8'b0011_0100;
    #1;
    check(1, nx, S2);
    check(2, y, 8'h92);
    check(3, y2.d, 7'h13);
    check(4, n, 3);
    check(5, m, 5);
    check(6, first, 2);
    check(7, par, 1);
    check(8, dly, 3);
    check(9, tab, 1);
    check(10, dec, 8'b0000xxxx);   // No change yet
    check(11, one, 3);
    check(12, runs, 1);
    check(13, asserted, 0);
    check(14, s, 8'h07);
    st = nx;
    k = 1;
    sel = 2;
    a.d = 3;
    #1;
    check(15, nx, S0);
    check(16, y, 8'h83);
    check(17, y2.d, 4);
    check(18, par, 0);
    check(19, tab, 4);
    check(20, dec, 4'b0100);
    check(21, asserted, 1);
    v = 8'h01;
    k = 0;
    #1;
    check(22, first, 0);
    check(23, par, 1);
    check(24, asserted, 0);
    check(25, dly, 1);
    check(26, runs, 1);
    $display("PASSED");
    $finish;
  end
endmodule
