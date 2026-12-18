.text
.globl test
.type test,@function
test:
mov x9, x30
mov x30, x1
ldr x0, [x0, w30, uxtw]
mov x30, x9
ret
.Lfunc_end0:
.size test,.-test
