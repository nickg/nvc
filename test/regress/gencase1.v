// A case generate construct without the generate keyword
module sub #(parameter N = 0) (output [3:0] y);
  case (N)
    0, 1: begin : g_a
      assign y = 4'd1;
    end
    2: begin : g_b
      assign y = 4'd2;
    end
    default: begin : g_c
      assign y = 4'd9;
    end
  endcase
endmodule

module gencase1;
  wire [3:0] y0, y1, y2, y3;
  sub #(.N(0)) u0 (y0);
  sub #(.N(1)) u1 (y1);
  sub #(.N(2)) u2 (y2);
  sub #(.N(3)) u3 (y3);
  initial begin
    #1;
    if (y0 === 4'd1 && y1 === 4'd1 && y2 === 4'd2 && y3 === 4'd9)
      $display("PASSED");
    else
      $display("FAILED %b %b %b %b", y0, y1, y2, y3);
  end
endmodule
