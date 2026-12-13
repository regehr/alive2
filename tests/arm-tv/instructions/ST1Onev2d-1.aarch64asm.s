	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	st1 {v0.2d}, [x0]
	ret
	.size	f, .-f
