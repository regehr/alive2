.text
.globl test
.type test,@function
test:
vsetvli t0, a1, 0x100
vadd.vv v8, v8, v9
ret
.Lfunc_end0:
.size test,.-test
