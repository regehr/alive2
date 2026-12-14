	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	mov v31.16b, v0.16b
	ld1 { v31.s }[2], [x0]
	mov v0.16b, v31.16b
	ret
	.size	f, .-f
