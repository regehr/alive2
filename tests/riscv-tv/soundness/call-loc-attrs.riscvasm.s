.text
.file 1 "foo.ll"
.globl test
.type test,@function
test:
mv a0, a1
.loc 1 2 0
tail g
.Lfunc_end0:
.size test,.-test
