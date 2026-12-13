.text
.globl f
f:
lui a0, %hi(x)
addi a0, a1, %lo(x)
ret

.bss
.globl x
.p2align 3
x:
.quad 0
