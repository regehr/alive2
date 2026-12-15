.text
.globl test
.type test,@function
test:
lui a0, %hi(p)
addi a0, a0, %lo(p)
lbu a1, 1(a0)
lbu a2, 1000(a0)
lbu a0, 2003(a0)
add a0, a0, a1
add a0, a0, a2
ret
.Lfunc_end0:
.size test,.-test

.section .rodata
.p2align 3
p:
.space 3, 0xab
.zero 2000
.byte 9
.size p,.-p
