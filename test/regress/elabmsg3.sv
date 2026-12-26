// Formats in the message of an elaboration system task
module elabmsg3;
  localparam logic [99:0] A = 100'd1 << 90;
  localparam logic [99:0] B = A + 100'd1;
  $info("%0d %h", B, B);
  $info("%5.2f|%s|%0s|%c|%-6s|%06h|%4d", 1.5, "ab", "cd", 8'h41, "xy",
        12'hab, -3);
  $warning("%z");
  initial $display("PASSED");
endmodule
