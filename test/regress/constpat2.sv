// The default item of an assignment pattern in functions
module constpat2;
  typedef struct packed { logic o; logic q; } r_t;

  function automatic r_t fill(input logic v);
    r_t r;
    r = '{default: v};
    return r;
  endfunction

  initial begin
    if (fill(1'b1) === 2'b11 && fill(1'b0) === 2'b00) $display("PASSED");
    else $display("FAILED %b %b", fill(1'b1), fill(1'b0));
  end
endmodule
