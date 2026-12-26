// Names of an enum as the bounds of a range
module erange1;
  typedef enum int { FIRST, SECOND, THIRD } pos_t;
  logic [7:0] a = 8'h5a, v = 0; wire [7:0] y; logic [SECOND:FIRST] w = 2'b11;
  assign y[7:SECOND] = a[7:SECOND];
  assign y[FIRST] = a[FIRST];
  initial begin
    #1 v[THIRD:FIRST] = 3'b101;
    if (y === 8'h5a && v === 8'h05 && a[THIRD:SECOND] === 2'b01 && $bits(w) == 2) $display("PASSED"); else $display("FAILED y=%b v=%b %b %0d", y, v, a[THIRD:SECOND], $bits(w));
  end
endmodule
