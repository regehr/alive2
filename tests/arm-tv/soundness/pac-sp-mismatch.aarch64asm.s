.text
.globl test
.type test,@function
test:
paciasp
stp x29, x30, [sp, #-16]!
autiasp
ldp x29, x30, [sp], #16
ret
.Lfunc_end0:
.size test,.-test
