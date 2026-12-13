	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	mov x9, x30
	mov x30, x0
	add w0, w30, #1
	mov x30, x9
	ret
	.size	f, .-f
