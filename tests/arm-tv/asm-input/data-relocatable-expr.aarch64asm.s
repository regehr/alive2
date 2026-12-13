	.text
	.globl	f
	.type	f,@function
f:
	ret
	.section .rodata
p:
	.xword f*2
