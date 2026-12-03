package pv is
  type cfg_t is record
    m : bit_vector;
  end record;
  constant N : natural := 4;
  constant LIT   : cfg_t(m(3 downto 0))     := (m => "1010");
  constant EXPR  : cfg_t(m(2*2-1 downto 0)) := (m => "1010");
  constant CONST : cfg_t(m(N-1 downto 0))   := (m => "1010");
  constant OTH   : cfg_t(m(2*2-1 downto 0)) := (m => (others => '1'));
  function get_lit   return cfg_t;
  function get_expr  return cfg_t;
  function get_const return cfg_t;
  function get_oth   return cfg_t;
end package;
package body pv is
  function get_lit   return cfg_t is begin return LIT;   end function;
  function get_expr  return cfg_t is begin return EXPR;  end function;
  function get_const return cfg_t is begin return CONST; end function;
  function get_oth   return cfg_t is begin return OTH;   end function;
end package body;

use work.pv.all;
entity issue1779 is end entity;
architecture a of issue1779 is
  constant D : cfg_t := EXPR;
begin
  process begin
    report "direct="     & boolean'image(D.m'ascending)
         & " get_lit="   & boolean'image(get_lit.m'ascending)
         & " get_expr="  & boolean'image(get_expr.m'ascending)
         & " get_const=" & boolean'image(get_const.m'ascending)
         & " get_oth="   & boolean'image(get_oth.m'ascending);
    assert not D.m'ascending;
    assert not get_lit.m'ascending;
    assert not get_expr.m'ascending;
    assert not get_const.m'ascending;
    assert not get_oth.m'ascending;
    wait;
  end process;
end architecture;
