	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	abs d0, d0
	ret
	.size	f, .-f
