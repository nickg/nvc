package issue1793_pkg is
    type rec_t is record
        a : bit;
        b : integer;
    end record;

    type int_ptr is access integer;

    type rec2_t is record
        p : int_ptr;
        v : bit_vector;
    end record;
end package;

-------------------------------------------------------------------------------

use work.issue1793_pkg.all;

entity issue1793_sub is
    generic ( G : natural );
end entity;

architecture test of issue1793_sub is
    type rec_array_t is array (0 to G - 1) of rec_t;
    type bit_array_t is array (0 to G - 1) of bit;
    type rec2_array_t is array (0 to G - 1) of rec2_t;

    signal s : rec_array_t := (others => ('0', 0));
    signal t : bit_array_t := (others => '0');
begin

    check: process is
        variable v1, v2 : rec2_array_t(open)(v(1 to 2));
    begin
        s(G - 1) <= ('1', G);
        t(G - 1) <= '1';
        v1(G - 1).v := "11";
        v2 := v1;
        wait for 1 ns;
        assert s(G - 1) = ('1', G);
        assert s'last_value = rec_array_t'(others => ('0', 0));
        assert s'last_event = 1 ns;
        assert t(G - 1) = '1';
        assert v2(G - 1).v = "11";
        wait;
    end process;

end architecture;

-------------------------------------------------------------------------------

entity issue1793 is
end entity;

architecture test of issue1793 is
begin

    u1: entity work.issue1793_sub
        generic map ( G => 1 );

    u2: entity work.issue1793_sub
        generic map ( G => 2 );

end architecture;
