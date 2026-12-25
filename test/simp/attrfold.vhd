package attrfold is
  type e is (A, B, C);

  constant c1 : e := e'pred(A);  -- Error
  constant c2 : e := e'pred(B);
  constant c3 : e := e'succ(B);
  constant c4 : e := e'succ(C);  -- Error
  constant c5 : e := e'leftof(B);
  constant c6 : e := e'rightof(B);

  constant c7 : integer := integer'succ(41);
  constant c8 : integer := integer'pred(0);
end package;
