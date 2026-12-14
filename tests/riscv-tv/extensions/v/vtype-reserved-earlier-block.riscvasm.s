.text
.globl test
.type test,@function
test:
j .L2
.L1:
vadd.vv v8, v8, v9
ret
.L2:
vsetvli t0, a1, 0x20
j .L1
.Lfunc_end0:
.size test,.-test
