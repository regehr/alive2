	.text
	.globl	f
	.type	f,@function
f:
	cbz x0, p
	ret
	.section .rodata
p:
	.byte 1
