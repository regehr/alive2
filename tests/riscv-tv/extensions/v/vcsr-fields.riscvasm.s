.text
.globl test
.type test,@function
test:
csrwi vcsr, 7
csrci vxrm, 1
csrr a0, vcsr
ret
.Lfunc_end0:
.size test,.-test
