-- Attributes of X'REVERSE_RANGE, issue #1804
entity attr23 is
end entity;

architecture test of attr23 is
    type matrix is array (natural range <>, natural range <>) of bit;
    subtype byte is bit_vector(7 downto 0);

    constant c : bit_vector(2 to 5) := (others => '0');

    constant c_left  : integer := c'reverse_range'left;
    constant c_right : integer := c'reverse_range'right;
    constant c_asc   : boolean := c'reverse_range'ascending;

    procedure check_vector (x           : in bit_vector;
                            left, right : in integer;
                            low, high   : in integer;
                            ascending   : in boolean) is
    begin
        assert x'reverse_range'left = left;
        assert x'reverse_range'right = right;
        assert x'reverse_range'low = low;
        assert x'reverse_range'high = high;
        assert x'reverse_range'ascending = ascending;

        -- Not affected
        assert x'range'left = right;
        assert x'range'right = left;
        assert x'range'ascending = not ascending;
    end procedure;

    procedure check_matrix (x : in matrix) is
    begin
        assert x'reverse_range(1)'left = 3;
        assert x'reverse_range(1)'right = 1;
        assert not x'reverse_range(1)'ascending;
        assert x'reverse_range(2)'left = 4;
        assert x'reverse_range(2)'right = 9;
        assert x'reverse_range(2)'ascending;
    end procedure;
begin

    process is
        variable v : bit_vector(7 downto 0);
        variable m : matrix(1 to 3, 9 downto 4);
        variable n : bit_vector(0 downto 1);
    begin
        -- Bounds known during analysis
        assert v'reverse_range'left = 0;
        assert v'reverse_range'right = 7;
        assert v'reverse_range'low = 0;
        assert v'reverse_range'high = 7;
        assert v'reverse_range'ascending;

        assert byte'reverse_range'left = 0;
        assert byte'reverse_range'right = 7;
        assert byte'reverse_range'ascending;

        assert c_left = 5;
        assert c_right = 2;
        assert not c_asc;

        assert m'reverse_range(1)'left = 3;
        assert m'reverse_range(1)'right = 1;
        assert not m'reverse_range(1)'ascending;
        assert m'reverse_range(2)'left = 4;
        assert m'reverse_range(2)'right = 9;
        assert m'reverse_range(2)'ascending;

        -- Null range
        assert n'reverse_range'left = 1;
        assert n'reverse_range'right = 0;
        assert n'reverse_range'ascending;

        -- Bounds only known at run time
        check_vector(v, 0, 7, 0, 7, true);
        check_vector(c, 5, 2, 2, 5, false);
        check_matrix(m);
        wait;
    end process;

end architecture;
