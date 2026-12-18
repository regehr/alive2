.text
.globl test
.type test,@function
test:
lui a0, %hi(g)
lw a0, %lo(g+4)(a0)
ret
.Lfunc_end0:
.size test,.-test
