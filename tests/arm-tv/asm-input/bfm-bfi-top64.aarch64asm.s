	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	bfi	x0, x1, #63, #1
	ret
