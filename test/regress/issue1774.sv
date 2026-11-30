module GND (output Y);
  assign Y = 1'b0;
endmodule

module issue1774;
  wire GND, VCC;
  wire n, positional, generated, typed, typed_high;

  GND GND_power_inst1 (.Y(n));
  assign GND = n;
  GND GND_power_inst2 (positional);

  VCC #(.VALUE(1'b1)) VCC_power_inst1 (.Y(VCC));

  generate
    if (1) begin : gen
      GND GND_power_inst3 (.Y(generated));
    end
    if (1) begin : types
      typedef logic GND;
      typedef logic VCC;
      GND value = 1'b1;
      GND values[1:0];
      GND GND_power_inst4 (.Y(typed));
      VCC #(.VALUE(1'b1)) VCC_power_inst2 (.Y(typed_high));

      initial begin
        values[0] = value;
        values[1] = ~value;
        #1;
        if ({value, values[0], values[1]} !== 3'b110)
          $display("FAILED");
      end
    end
  endgenerate

  initial begin
    #1;
    if ({GND, VCC, positional, generated, typed, typed_high} !== 6'b010001)
      $display("FAILED");
    else
      $display("PASSED");
  end
endmodule

module VCC #(parameter VALUE = 1'b0) (output Y);
  assign Y = VALUE;
endmodule
