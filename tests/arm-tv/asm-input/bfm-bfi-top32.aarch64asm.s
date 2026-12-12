	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	bfi	w0, w1, #1, #31
	ret
