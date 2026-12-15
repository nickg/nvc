entity issue1796_sub is
    generic ( MODE : string; EXPECT : string );
end entity;

architecture test of issue1796_sub is
begin
    assert MODE = EXPECT report MODE severity failure;
end architecture;

-------------------------------------------------------------------------------

entity issue1796 is
end entity;

architecture test of issue1796 is
    signal b : boolean;
    signal n : integer := 42;
begin

    -- Conditional expression of unconstrained array type with branches
    -- of different lengths
    p1: process is
        procedure check (s, expect : string) is
        begin
            assert s'length = expect'length severity failure;
            assert s = expect report s severity failure;
        end procedure;

        procedure check_decl (x : boolean; len : natural;
                              expect : string) is
            constant c : string := "a" when x else "bcd";
            variable v : string(1 to len) :=
                "xyz" when x else "pqr";
        begin
            check(c, expect);
            check(v, "xyz" when x else "pqr");
        end procedure;

        procedure check_mismatch (x : boolean; len : natural) is
            variable v : string(1 to len) := "abc" when x else "abcde";
        begin
        end procedure;
    begin
        check("DIRECT" when b else "CASCADE", "CASCADE");
        check(integer'image(n) when b else "CASCADE", "CASCADE");
        check("x" when b else "yy" when not b else "zzz", "yy");
        check_decl(b, 3, "bcd");
        b <= true;
        wait for 0 ns;
        check("DIRECT" when b else "CASCADE", "DIRECT");
        check(integer'image(n) when b else "CASCADE", "42");
        check("x" when b else "yy" when not b else "zzz", "x");
        check_decl(b, 3, "a");
        check_mismatch(not b, 3);       -- Error
        wait;
    end process;

    -- As generic actual where the condition is a generate parameter
    g: for i in 0 to 1 generate
        u: entity work.issue1796_sub
            generic map (
                MODE   => "DIRECT" when i = 0 else "CASCADE",
                EXPECT => "DIRECT" when i = 0 else "CASCADE" );
    end generate;

end architecture;
