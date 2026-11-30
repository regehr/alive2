.text
.globl test
.type test,@function
test:
vsetvli a0, zero, e32, m2, ta, ma
vsadd.vv v8, v8, v10
csrr a0, vxsat
ret
.Lfunc_end0:
.size test,.-test
