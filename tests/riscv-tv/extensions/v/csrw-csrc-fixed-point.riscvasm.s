.text
.globl test
.type test,@function
test:
csrw vxrm, a0
csrr a2, vxrm
csrwi vxsat, 1
csrc vxsat, a1
csrr a3, vxsat
slli a2, a2, 1
or a0, a2, a3
ret
.Lfunc_end0:
.size test,.-test
