	.text
	.globl	f
	.type	f,@function
f:
	ret
	.section .rodata
p:
	.space g-p
g:
	.byte 1
