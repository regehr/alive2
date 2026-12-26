	.text
	.globl	f
	.type	f,@function
f:
	sub	sp, sp, #16
	mov	x1, #1
	mov	x2, #2
	stnp	x2, x1, [sp]
	ldr	x0, [sp]
	add	sp, sp, #16
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
