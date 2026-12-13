	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	st1 {v0.8h}, [x0], #16
	st1 {v1.8h}, [x0]
	ret
	.size	f, .-f
