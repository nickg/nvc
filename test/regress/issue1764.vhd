entity issue1764_ram is
end entity;

architecture rtl of issue1764_ram is
begin
    b : block
        signal ce_reg : bit;
    begin
        process is
            procedure reset_regs is
            begin
                ce_reg <= '0';
            end procedure;
        begin
            reset_regs;
            wait;
        end process;
    end block;

    g : for k in 1 to 1 generate
        process is
        begin
            wait;
        end process;
    end generate;
end architecture;

entity issue1764 is
end entity;

architecture test of issue1764 is
begin
    ram0 : entity work.issue1764_ram;
    ram1 : entity work.issue1764_ram;

    process is
    begin
        wait for 1 ns;
        report "PASSED";
        wait;
    end process;
end architecture;
