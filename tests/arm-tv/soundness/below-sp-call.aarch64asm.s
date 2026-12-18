.text
.globl test
.type test,@function
test:
stp x30, x0, [sp, #-16]
bl g
ldp x30, x0, [sp, #-16]
ret
.Lfunc_end0:
.size test,.-test
