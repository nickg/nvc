entity issue1781 is
end entity;

architecture test of issue1781 is
    signal s : bit := '0';
begin

    process is
    begin
        -- Transaction at 1 ns delta 0 makes S active in delta 1
        wait for 1 ns;
        s <= '0';
        wait for 0 ns;                  -- 1 ns + 1
        assert s'active;

        -- At 2 ns delta 1 the driver was last active in a delta cycle
        -- with the same number but at an earlier time
        wait for 1 ns;
        wait for 0 ns;                  -- 2 ns + 1
        s <= '0';
        assert not s'active report "S'ACTIVE true with no transaction";
        wait;
    end process;

end architecture;
