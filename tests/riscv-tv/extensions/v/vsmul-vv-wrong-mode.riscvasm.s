.text
.globl test
.type test,@function
test:
csrwi vxrm, 2
vsetvli a0, zero, e16, m1, ta, ma
vsmul.vv v8, v8, v9
ret
.Lfunc_end0:
.size test,.-test
