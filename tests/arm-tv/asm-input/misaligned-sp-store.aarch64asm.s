	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	sub	sp, sp, #8
	str	x0, [sp]
	add	sp, sp, #8
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
