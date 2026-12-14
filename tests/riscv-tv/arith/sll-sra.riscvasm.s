.text
.globl test
.type test,@function
test:
sll a0, a0, a1
sra a2, a2, a1
xor a0, a0, a2
ret
.Lfunc_end0:
.size test,.-test
