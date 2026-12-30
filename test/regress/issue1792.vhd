package issue1792_util is
  function calc_width return positive;
end package;

package body issue1792_util is
  function calc_width return positive is
  begin
    return 5;
  end function;
end package body;

use work.issue1792_util.all;

package issue1792_types is
  constant width : positive := calc_width;

  type config_t is record
    a : bit_vector(width - 1 downto 0);
    b : bit_vector(width - 1 downto 0);
  end record;

  function to_config(s : bit_vector(2 * width - 1 downto 0))
    return config_t;
end package;

package body issue1792_types is
  function to_config(s : bit_vector(2 * width - 1 downto 0))
    return config_t is
  begin
    return (a => s(2 * width - 1 downto width),
            b => s(width - 1 downto 0));
  end function;
end package body;

use work.issue1792_types.all;

entity issue1792_sub is
  port (config : in config_t);
end entity;

architecture test of issue1792_sub is
begin
  process
  begin
    wait for 2 ns;
    assert config.a = "00110" severity failure;
    assert config.b = "00110" severity failure;
    report "TEST PASSED";
    wait;
  end process;
end architecture;

use work.issue1792_types.all;

entity issue1792 is
end entity;

architecture test of issue1792 is
  signal s : bit_vector(2 * width - 1 downto 0) := "0011000110";
begin
  sub: entity work.issue1792_sub
    port map (config => to_config(s));
end architecture;
