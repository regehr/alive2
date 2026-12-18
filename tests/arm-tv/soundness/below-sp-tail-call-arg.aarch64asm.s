.text
.globl test
.type test,@function
test:
mov w8, #42
str x8, [sp, #-16]
sub x0, sp, #16
b g
.Lfunc_end0:
.size test,.-test
