.text
.globl test
.type test,@function
test:
lui a0, %hi(g+8192)
lw a0, %lo(g)(a0)
ret
.Lfunc_end0:
.size test,.-test
