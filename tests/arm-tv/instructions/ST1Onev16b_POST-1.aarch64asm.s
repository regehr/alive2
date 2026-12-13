	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	st1 {v0.16b}, [x0], #16
	st1 {v1.16b}, [x0]
	ret
	.size	f, .-f
