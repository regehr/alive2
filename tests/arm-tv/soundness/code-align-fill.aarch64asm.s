.text
.globl test
.type test,@function
test:
nop
.balign 64, 0xff
ret
.Lfunc_end0:
.size test,.-test
