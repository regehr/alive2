	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	stur x1, [x0, #-8]
	ret
	.size	f, .-f
