	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	stur w1, [x0, #-4]
	ret
	.size	f, .-f
