set -xe

! nvc -a $TESTDIR/regress/elabmsg2.sv -e elabmsg2 >out.txt 2>&1
cat out.txt

# The messages of all the instances are reported
grep "Fatal: .*W is 12 but must be a multiple of 8" out.txt
grep "while elaborating elabmsg2.u1.g_check" out.txt
grep "Error: .*W is 72 but must be from 1 to 64" out.txt
grep "cannot reference net 'n' in constant expression" out.txt

cat >other.v <<EOT
module other;
  \$display("hello");
endmodule
EOT

! nvc -a other.v >out.txt 2>&1
cat out.txt
grep "system task '\$display' cannot be called outside of a procedure" out.txt
