.text
.globl test
.type test,@function
test:
csrwi vxrm, 1
vsetvli a0, zero, e8, m1, ta, ma
vnclipu.wi v8, v8, 4
ret
.Lfunc_end0:
.size test,.-test
