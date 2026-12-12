	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	ubfx x0, x1, #62, #1
	ret
