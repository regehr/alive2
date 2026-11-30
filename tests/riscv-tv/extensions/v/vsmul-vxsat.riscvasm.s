.text
.globl test
.type test,@function
test:
csrwi vxsat, 0
vsetvli a0, zero, e16, m1, ta, ma
vsmul.vv v8, v8, v9
csrr a0, vxsat
ret
.Lfunc_end0:
.size test,.-test
