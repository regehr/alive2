	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	ld1 {v1.2s}, [x0], #8
	ld1 {v0.2s}, [x0]
	ret
	.size	f, .-f
