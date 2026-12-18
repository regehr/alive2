.text
.globl test
.type test,@function
test:
li a0, 42
sd a0, -16(sp)
addi a0, sp, -16
tail g
.Lfunc_end0:
.size test,.-test
