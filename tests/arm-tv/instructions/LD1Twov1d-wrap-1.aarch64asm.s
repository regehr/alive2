	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	ld1 { v31.1d, v0.1d }, [x0]
	ret
	.size	f, .-f
