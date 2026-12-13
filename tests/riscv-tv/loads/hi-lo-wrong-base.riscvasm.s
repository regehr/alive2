.text
.globl f
f:
lui a0, %hi(x)
ld a0, %lo(x)(a1)
ret

.bss
.globl x
.p2align 3
x:
.quad 0
