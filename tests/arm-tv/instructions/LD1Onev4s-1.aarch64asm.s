	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	ld1 {v0.4s}, [x0]
	ret
	.size	f, .-f
