module specify8;

    reg rst  = 1'b0;
    reg rst_en = 1'b0;

    sub i_sub(
        .rst    (rst),
        .rst_en (rst_en)
    );


    initial
    begin
        #20;
        $finish;
    end

    initial
    begin
        #1;
        rst = 1;
        #3;
        rst = 0;
        #6;
        rst = 1;
        #1;
        rst = 0;
        #2;
        rst = 1;
    end

endmodule

module sub(
    input rst,
    input rst_en
);

  specify
    // Check fires (positive pulse width < limit):
    //      pulse width:    3
    //      limit:          4
    //      threshold       2
    //  at time 4
    // Check does not fire (threshold < positive pulse width):
    //  at time 11
    $width(posedge rst, 4, 2);

    // Check does not fire:
    //  pulse width = limit at time 4
    //  pulse width = threshold at time 11
    $width(posedge rst, 3, 1);

    // Check does not fire:
    //  at time 1 - time 0 not taken as posedge
    //  at time 9 - pulse width > limit
    // Check fires (negative pulse)
    //  at time 13 - threshold < pulse width < limit
    $width(negedge rst, 3, 1);

    // Check does not fire (always gated)
    $width(posedge rst &&& rst_en, 10, 0);
    $width(negedge rst &&& rst_en, 10, 0);

  endspecify

endmodule
