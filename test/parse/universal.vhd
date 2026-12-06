entity e is
end entity;

architecture a of e is
    constant k1 : universal_integer := 123;  -- Error
    constant k2 : universal_real := 1.23;  -- Error
begin
end architecture;
