	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	sub	sp, sp, #16
	dup	v0.2d, x0
	mov	v1.16b, v0.16b
	st1	{ v0.1d, v1.1d }, [sp]
	ldr	x0, [sp, #8]
	add	sp, sp, #16
	ret
	.size	f, .-f
