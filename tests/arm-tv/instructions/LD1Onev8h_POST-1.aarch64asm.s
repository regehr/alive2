	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	ld1 {v1.8h}, [x0], #16
	ld1 {v0.8h}, [x0]
	ret
	.size	f, .-f
