entity issue1783 is
end entity;

architecture a of issue1783 is
  type t_e is (A, B, C);
begin
  process
    variable v : t_e := A;
    variable n : natural := 0;
  begin
    case v is
      when t_e'pred(B) => n := 1; -- fatal error: "expression cannot be folded to an integer constant"
      when others      => n := 2;
    end case;
    assert n = 1 severity failure;
    report "TEST PASSED";
    wait;
  end process;
end architecture;
