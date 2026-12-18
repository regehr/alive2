.text
.globl test
.type test,@function
test:
lui a0, %hi(g)
addi a0, a0, %lo(g)
ret
.set g, h+4
.Lfunc_end0:
.size test,.-test
