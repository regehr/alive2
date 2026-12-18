.text
.globl test
.type test,@function
test:
stp x0, x30, [sp, #-16]!
mov x0, xzr
mov x1, xzr
mov x2, xzr
mov x3, xzr
mov x4, xzr
mov x5, xzr
mov x6, xzr
mov x7, xzr
bl g
ldp x0, x30, [sp], #16
ret
.Lfunc_end0:
.size test,.-test
