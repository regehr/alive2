.text
.globl test
.type test,@function
test:
mv t1, a0
mv a0, a1
jr t1
.Lfunc_end0:
.size test,.-test
