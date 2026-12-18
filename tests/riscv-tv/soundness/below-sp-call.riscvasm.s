.text
.globl test
.type test,@function
test:
sd ra, -8(sp)
sd a0, -16(sp)
call g
ld a0, -16(sp)
ld ra, -8(sp)
ret
.Lfunc_end0:
.size test,.-test
