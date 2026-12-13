	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	ld2 { v31.2d, v0.2d }, [x0]
	ret
	.size	f, .-f
