.text
.globl test
.type test,@function
test:
bclr a2, a0, a1
bext a3, a0, a1
binv a0, a0, a1
add a2, a2, a3
add a0, a2, a0
ret
.Lfunc_end0:
.size test,.-test
