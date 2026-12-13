	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	sub	sp, sp, #64
	dup	v0.2d, x0
	mov	v1.16b, v0.16b
	mov	v2.16b, v0.16b
	mov	v3.16b, v0.16b
	st1	{ v0.2d, v1.2d, v2.2d, v3.2d }, [sp]
	ldr	x0, [sp, #56]
	add	sp, sp, #64
	ret
	.size	f, .-f
