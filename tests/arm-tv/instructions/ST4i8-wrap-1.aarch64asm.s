	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	mov	v31.16b, v0.16b
	mov	v0.16b, v1.16b
	mov	v1.16b, v2.16b
	mov	v2.16b, v3.16b
	st4	{ v31.b, v0.b, v1.b, v2.b }[9], [x0]
	ret
	.size	f, .-f
