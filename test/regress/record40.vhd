entity record40 is
end entity;

architecture test of record40 is

    type int_array is array (integer range <>) of integer;

    type state_proto_t is record
        value : int_array;
    end record;

    subtype state_t is state_proto_t (value (0 to 3));

    function init_words (n : natural) return int_array is
        variable v : int_array (0 to n - 1);
    begin
        for i in 0 to n - 1 loop
            v (i) := i;
        end loop;
        return v;
    end function;

    signal registers : state_t := (value => init_words (4));

begin

    process is
    begin
        wait for 1 ns;

        assert registers.value = (0, 1, 2, 3)
            report "registers.value incorrect" severity failure;

        wait;
    end process;

end architecture;
