.text
.globl test
.type test,@function
test:
srlw a1, a0, a1
sraiw a0, a0, 7
addw a0, a0, a1
ret
.Lfunc_end0:
.size test,.-test
