.text
.globl f
f:
lui a0, %hi(y)
ld a1, %lo(x)(a0)
li a2, 1
sd a2, %lo(y)(a0)
mv a0, a1
ret

.bss
.globl x
.p2align 3
x:
.quad 0
.globl y
.p2align 3
y:
.quad 0
