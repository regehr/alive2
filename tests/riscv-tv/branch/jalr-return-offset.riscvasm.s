.text
.globl test
.type test,@function
test:
jalr zero, 4(ra)
.Lfunc_end0:
.size test,.-test
