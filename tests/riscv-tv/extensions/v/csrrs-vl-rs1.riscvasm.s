.text
.globl test
.type test,@function
test:
csrrs a0, vl, a1
ret
.Lfunc_end0:
.size test,.-test
