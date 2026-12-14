.text
.globl test
.type test,@function
test:
j .L2
.L1:
vsetvli zero, zero, e8, m1, ta, ma
ret
.L2:
vsetvli t0, a1, 0x20
j .L1
.Lfunc_end0:
.size test,.-test
