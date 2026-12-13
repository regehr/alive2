	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	sub	sp, sp, #32
	str	x30, [sp, #16]
	add	x0, sp, #8
	add	x1, sp, #24
	bl	sincos
	ldr	d0, [sp, #8]
	ldr	d1, [sp, #24]
	ldr	x30, [sp, #16]
	fsub	d0, d1, d0
	add	sp, sp, #32
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
