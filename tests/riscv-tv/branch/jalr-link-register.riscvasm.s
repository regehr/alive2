.text
.globl test
.type test,@function
test:
jalr t0, 0(a0)
ret
.Lfunc_end0:
.size test,.-test
