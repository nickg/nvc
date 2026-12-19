entity sub1784 is
    port (
        i_data : in bit_vector
    );
end entity;

architecture a of sub1784 is
begin
    process is
    begin
        wait for 0 ns;
        assert i_data'length = 8;
        assert i_data'left = 7;
        assert i_data'right = 0;
        assert i_data = X"A5";
        wait;
    end process;
end architecture;

entity issue1784 is
end entity;

architecture test of issue1784 is
    subtype t8 is bit_vector(7 downto 0);
    type unsigned is array (natural range <>) of bit;
    signal x : unsigned(7 downto 0) := X"A5";
begin

    u : entity work.sub1784
        port map (
            i_data => t8(x)
        );

end architecture;
