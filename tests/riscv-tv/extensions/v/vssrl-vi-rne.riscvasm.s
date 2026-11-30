.text
.globl test
.type test,@function
test:
csrwi vxrm, 1
vsetvli a0, zero, e32, m1, ta, ma
vssrl.vi v8, v8, 3
ret
.Lfunc_end0:
.size test,.-test
