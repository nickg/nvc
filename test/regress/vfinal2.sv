// Final procedures run once at the end of the simulation, also after
// $finish and in every instance
module sub #(parameter int N = 0);
  int count = 0;
  always #10 count++;
  final $display("sub %0d count %0d at %0t", N, count, $time);
endmodule

module vfinal2;
  int x = 0;
  sub #(1) u1 ();
  sub #(2) u2 ();
  final begin
    x = x + 1;
    if (x == 6) $display("top x %0d", x);
  end
  initial begin
    x = 5;
    #35 $display("finish");
    $finish;
  end
endmodule
