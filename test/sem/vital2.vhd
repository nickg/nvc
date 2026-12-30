library ieee;
use ieee.vital_timing.all;

entity vital2_a is
    attribute vital_level0 of vital2_a : entity is true;  -- OK
end entity;

-------------------------------------------------------------------------------

library ieee;
use ieee.vital_timing.all;

entity vital2_b is
    constant c : integer := 1;          -- Error
    attribute vital_level0 of c : constant is true;  -- Error
    attribute vital_level0 of vital2_b : entity is true;
end entity;

-------------------------------------------------------------------------------

library ieee;
use ieee.vital_timing.all;

entity vital2_c is
    attribute vital_level0 of vital2_c : entity is 1 = 1;  -- Warning
end entity;

--------------------------------------------------------------

library ieee;
use ieee.vital_timing.all;

entity vital2_d is
    constant c : integer := 1;          -- Error
    attribute vital_level0 of vital2_d : entity is true;
end entity;

--------------------------------------------------------------

library ieee;
use ieee.vital_timing.all;
use ieee.std_logic_1164.all;

entity vital2_e is
    generic (
        TimingChecksOn : integer := 1 );  -- Error
    port (
        Logic : in std_logic;           -- OK
        With_Underscore : in std_logic; -- Error
        WithInteger : in integer;       -- Error
        Vec : in std_logic_vector;      -- OK
        BadVec : in bit_vector;         -- Error
        Rec : in VitalPeriodDataType ); -- Error
    attribute vital_level0 of vital2_e : entity is true;
end entity;

-------------------------------------------------------------------------------

architecture test of vital2_a is
    attribute vital_level0 of test : architecture is true;  -- OK
begin
end architecture;

-------------------------------------------------------------------------------

entity vital2_f is
end entity;

-------------------------------------------------------------------------------

library ieee;
use ieee.vital_timing.all;

architecture test of vital2_f is
    attribute vital_level0 of test : architecture is true;  -- Error
begin
end architecture;
