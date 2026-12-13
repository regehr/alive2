	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	st1 {v0.4s}, [x0], #16
	st1 {v1.4s}, [x0]
	ret
	.size	f, .-f
