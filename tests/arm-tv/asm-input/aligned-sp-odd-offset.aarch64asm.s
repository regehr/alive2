	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	sub	sp, sp, #16
	str	w0, [sp, #4]
	ldr	w0, [sp, #4]
	add	sp, sp, #16
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
