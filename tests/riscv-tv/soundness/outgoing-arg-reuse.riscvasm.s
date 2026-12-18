.text
.globl test
.type test,@function
test:
addi sp, sp, -16
sd ra, 8(sp)
sd a0, 0(sp)
li a0, 0
li a1, 0
li a2, 0
li a3, 0
li a4, 0
li a5, 0
li a6, 0
li a7, 0
call g
ld a0, 0(sp)
ld ra, 8(sp)
addi sp, sp, 16
ret
.Lfunc_end0:
.size test,.-test
