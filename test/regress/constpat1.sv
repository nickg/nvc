// The names of the members in an assignment pattern are not references
// to variables
module constpat1;
  typedef struct packed { logic valid; logic [6:0] data; } word_t;
  typedef struct packed { logic [3:0] hi; logic [3:0] lo; } pair_t;

  function automatic word_t pack(input logic [6:0] v);
    word_t r;
    r = '{valid: 1'b1, data: v};
    return r;
  endfunction

  function automatic pair_t make(input logic [3:0] v);
    pair_t r;
    r = '{lo: v, hi: v + 4'd1};
    return r;
  endfunction

  localparam [7:0] K = make(4'd2);
  localparam [7:0] P = pack(7'h15);
  logic [K[3:0]:0] w;
  word_t a;

  initial begin
    w = 4'b1111;
    a = pack(7'h2a);
    if (K === 8'h32 && P === 8'h95 && w === 3'b111 && a === 8'haa)
      $display("PASSED");
    else
      $display("FAILED %h %h %b %h", K, P, w, a);
    $finish;
  end
endmodule
