	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	mov	w0, #1
	b	g
	.size	f, .-f
