	.text
	.globl	f
	.type	f,@function
f:
	ldr	x0, [sp]
	str	xzr, [sp]
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
