.text
.globl test
.type test,@function
test:
str x30, [sp, #-16]!
adrp x8, g
bl h
ldr x0, [x8, :lo12:g]
ldr x30, [sp], #16
ret
.Lfunc_end0:
.size test,.-test
