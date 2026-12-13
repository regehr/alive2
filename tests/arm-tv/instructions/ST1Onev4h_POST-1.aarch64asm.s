	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	st1 {v0.4h}, [x0], #8
	st1 {v1.4h}, [x0]
	ret
	.size	f, .-f
