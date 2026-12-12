	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	sbfx w0, w1, #3, #5
	ret
