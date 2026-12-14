.text
.globl test
.type test,@function
test:
bltu a0, a1, .LBB0_2
li a0, 2
ret
.LBB0_2:
li a0, 1
ret
.Lfunc_end0:
.size test,.-test
