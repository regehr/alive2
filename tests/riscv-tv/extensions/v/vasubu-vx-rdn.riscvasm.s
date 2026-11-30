.text
.globl test
.type test,@function
test:
csrwi vxrm, 2
vsetvli a1, zero, e8, m1, ta, ma
vasubu.vx v8, v8, a0
ret
.Lfunc_end0:
.size test,.-test
