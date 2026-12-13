	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	mov	x16, x0
	add	x0, x16, #1
	ret
	.size	f, .-f
