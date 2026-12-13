	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	ld1 {v0.1d, v1.1d}, [x0]
	add d0, d0, d1
	ret
	.size	f, .-f
