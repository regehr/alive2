	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	st1 {v0.2s}, [x0], #8
	st1 {v1.2s}, [x0]
	ret
	.size	f, .-f
