.text
.globl test
.type test,@function
test:
addi a0, a0, %pcrel_lo(test)
ret
.Lfunc_end0:
.size test,.-test
