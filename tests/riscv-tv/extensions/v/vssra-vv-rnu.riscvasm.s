.text
.globl test
.type test,@function
test:
csrwi vxrm, 0
vsetvli a0, zero, e16, m1, ta, ma
vssra.vv v8, v8, v9
ret
.Lfunc_end0:
.size test,.-test
