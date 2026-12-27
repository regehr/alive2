	.text
	.file	1 "foo.ll"
	.globl	f
	.type	f,@function
f:
	.loc 1 1 0
	mov	x2, #1000
	movk	x2, #1, lsl #32
	b	memcpy
	.size	f, .-f
