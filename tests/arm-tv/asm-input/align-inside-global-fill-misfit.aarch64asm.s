	.text
	.globl	f
	.type	f,@function
f:
	ret
	.section .rodata
	.p2align 3
p:
	.byte 1
	.balignw 8, 0x1234
	.byte 2
	.size p, .-p
