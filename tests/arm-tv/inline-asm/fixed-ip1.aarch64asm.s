	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	mov	x17, x0
	add	x0, x17, #1
	ret
	.size	f, .-f
