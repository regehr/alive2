	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	mov w0, wsp
	mov x1, sp
	sub w0, w0, w1
	ret
	.size	f, .-f
