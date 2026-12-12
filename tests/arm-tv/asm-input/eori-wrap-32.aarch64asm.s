	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	eor w0, w1, #0x80000001
	ret
