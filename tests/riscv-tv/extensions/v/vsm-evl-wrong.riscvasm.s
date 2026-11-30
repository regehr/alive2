.text
.globl test
.type test,@function
test:
vsetvli a2, zero, e8, mf4, ta, ma
vlm.v v8, (a0)
vsetvli a2, zero, e8, m1, ta, ma
vsm.v v8, (a1)
ret
.Lfunc_end0:
.size test,.-test
