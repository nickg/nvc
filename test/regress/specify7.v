module specify7;

    reg clk     = 1'b0;
    reg clk_en  = 1'b0;

    sub i_sub(
        .clk    (clk),
        .clk_en (clk_en)
    );

    assign #5 clk = ~clk;

    initial
    begin
        #29;
        $finish;
    end

    initial
    begin
        #14;
        clk_en = 1;
        #2;
        clk_en = 0;
        #8;
        clk_en = 1;
    end

endmodule

module sub(
    input clk,
    input clk_en
);

  specify
    // Check fires (period limit):
    //      actual period: 10
    //      limit:         11
    // Should fail at time 15 and 25
    $period(posedge clk, 11);

    // Check does not fire when first edge
    // is at time lower than the limit
    $period(posedge clk, 6);

    // Check does not fire when being gated, but fires when
    // being ungated
    //  3 pos-edges present
    $period(posedge clk &&& clk_en, 11);

    // Check fires (negative edge)
    $period(negedge clk, 15);

    // Check does not fire (period equal to time)
    $period(posedge clk, 10);
    $period(negedge clk, 10);

  endspecify

endmodule
