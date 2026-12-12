	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	sbfx x0, x1, #1, #62
	ret
