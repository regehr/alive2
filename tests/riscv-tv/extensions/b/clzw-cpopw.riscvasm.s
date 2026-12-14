.text
.globl test
.type test,@function
test:
clzw a1, a0
cpopw a0, a0
add a0, a0, a1
ret
.Lfunc_end0:
.size test,.-test
