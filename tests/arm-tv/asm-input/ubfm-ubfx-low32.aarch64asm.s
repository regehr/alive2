	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	ubfx w0, w1, #0, #5
	ret
