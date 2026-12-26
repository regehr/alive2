	.text
	.globl	f
	.type	f,@function
f:
	str	xzr, [sp, #400]
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
