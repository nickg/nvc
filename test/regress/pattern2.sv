// Assignment patterns as operands of the conditional operator
module pattern2;
  typedef struct packed { logic [7:0] pg; logic [2:0] ty; } p_t;
  p_t b, y, q;
  logic [3:0] v;
  logic s, t;

  initial begin
    b = '{pg: 1, ty: 2};
    q = 0;
    s = 1;
    t = 0;
    y = s ? '{pg: 9, ty: 6} : b;
    if (y !== {8'd9, 3'd6}) begin $display("FAILED 1 %b", y); $finish; end
    y = !s ? '{pg: 9, ty: 6} : b;
    if (y !== {8'd1, 3'd2}) begin $display("FAILED 2 %b", y); $finish; end
    y = t ? b : s ? '{pg: 7, ty: 5} : '{default: 0};
    if (y !== {8'd7, 3'd5}) begin $display("FAILED 3 %b", y); $finish; end
    y = (t ? ('{pg: 3, ty: 3}) : ('{pg: 4, ty: 4}));
    if (y !== {8'd4, 3'd4}) begin $display("FAILED 4 %b", y); $finish; end
    v = t ? 0 : '{3: 1, 0: 1, default: 0};
    if (v !== 4'b1001) begin $display("FAILED 5 %b", v); $finish; end
    q <= s ? '{pg: 2, ty: 1} : q;
    #1;
    if (q !== {8'd2, 3'd1}) begin $display("FAILED 6 %b", q); $finish; end
    q <= '{pg: 3, ty: 0};
    #1;
    if (q !== {8'd3, 3'd0}) begin $display("FAILED 7 %b", q); $finish; end
    $display("PASSED");
  end
endmodule
