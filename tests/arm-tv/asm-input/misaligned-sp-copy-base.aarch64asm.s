	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	sub	sp, sp, #8
	mov	x8, sp
	str	x0, [x8]
	ldr	x0, [x8]
	add	sp, sp, #8
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
