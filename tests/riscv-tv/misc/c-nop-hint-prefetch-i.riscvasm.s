.text
.globl test
.type test,@function
test:
c.nop 1
prefetch.i 0(a0)
addi a0, a0, 1
ret
.Lfunc_end0:
.size test,.-test
