	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	sub	sp, sp, #32
	dup	v0.2d, x0
	mov	v1.16b, v0.16b
	st1	{ v0.2d, v1.2d }, [sp]
	ldr	x0, [sp, #24]
	add	sp, sp, #32
	ret
	.size	f, .-f
