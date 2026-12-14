.text
.globl test
.type test,@function
test:
min a0, a0, a1
andn a0, a0, a2
ret
.Lfunc_end0:
.size test,.-test
