.text
.globl test
.type test,@function
test:
vsetvli t0, zero, e8, m4, ta, ma
vcpop.m a0, v0
ret
.Lfunc_end0:
.size test,.-test
