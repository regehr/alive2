.text
.globl test
.type test,@function
test:
zext.h a0, a0
maxu a0, a0, a1
ret
.Lfunc_end0:
.size test,.-test
