.text
.globl test
.type test,@function
test:
auipc a0, 1
li a0, 0
ret
.Lfunc_end0:
.size test,.-test
