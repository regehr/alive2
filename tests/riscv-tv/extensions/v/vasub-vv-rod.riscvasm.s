.text
.globl test
.type test,@function
test:
csrwi vxrm, 3
vsetvli a0, zero, e8, m1, ta, ma
vasub.vv v8, v8, v9
ret
.Lfunc_end0:
.size test,.-test
