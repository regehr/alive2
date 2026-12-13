	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	ld1 {v1.8b}, [x0], #8
	ld1 {v0.8b}, [x0]
	ret
	.size	f, .-f
