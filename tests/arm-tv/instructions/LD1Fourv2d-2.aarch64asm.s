	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	ld1 { v0.2d, v1.2d, v2.2d, v3.2d }, [x0]
	mov v0.16b, v3.16b
	ret
	.size	f, .-f
