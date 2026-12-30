-- Elaborate with --no-timing-checks
--

library ieee;
use ieee.vital_timing.all;

entity model1 is
    generic ( TimingChecksOn : boolean := true );
    attribute vital_level0 of model1 : entity is true;
end entity;

architecture test of model1 is
    attribute vital_level0 of test : architecture is true;
    constant c1 : boolean := TimingChecksOn;
begin
end architecture;

-------------------------------------------------------------------------------

library ieee;
use ieee.vital_timing.all;

entity vital2 is
    generic ( TimingChecksOn : boolean );
    attribute vital_level0 of vital2 : entity is true;
end entity;

architecture test of vital2 is
    attribute vital_level0 of test : architecture is true;

    component model1 is
        generic ( TimingChecksOn : boolean := true );
    end component;

    component model1_b is
    end component;

    for all : model1_b use entity work.model1;
begin

    u1: entity work.model1;

    u2: entity work.model1 generic map (true);

    u3: component model1;

    u4: component model1 generic map (true);

    u5: component model1_b;

    check: process is
    begin
        assert not TimingChecksOn;
        assert not << constant u1.c1 : boolean >>;
        assert << constant u2.c1 : boolean >>;
        assert not << constant u3.c1 : boolean >>;
        assert << constant u4.c1 : boolean >>;
        assert not << constant u5.c1 : boolean >>;
        wait;
    end process;

end architecture;
