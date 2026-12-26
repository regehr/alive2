	.text
	.globl	f
	.type	f,@function
f:
	str	xzr, [sp]
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
