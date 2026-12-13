	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	sub	sp, sp, #32
	dup	v0.2d, x0
	mov	v1.16b, v0.16b
	mov	v2.16b, v0.16b
	mov	v3.16b, v0.16b
	st1	{ v0.1d, v1.1d, v2.1d, v3.1d }, [sp]
	ldr	x0, [sp, #24]
	add	sp, sp, #32
	ret
	.size	f, .-f
