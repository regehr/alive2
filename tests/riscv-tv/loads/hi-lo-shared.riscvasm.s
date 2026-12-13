.text
.globl f
f:
lui a1, %hi(x)
mv a2, a1
ld a0, %lo(x)(a1)
ld a1, %lo(x+8)(a2)
add a0, a0, a1
ret

.bss
.globl x
.p2align 4
x:
.zero 16
