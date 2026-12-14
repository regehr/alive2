.text
.globl test
.type test,@function
test:
addi a0, a0, %tprel_lo(x)
ret
.Lfunc_end0:
.size test,.-test
