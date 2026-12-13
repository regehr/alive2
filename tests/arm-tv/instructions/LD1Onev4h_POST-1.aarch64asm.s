	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	ld1 {v1.4h}, [x0], #8
	ld1 {v0.4h}, [x0]
	ret
	.size	f, .-f
