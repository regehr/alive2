	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	str	x0, [sp, #-8]!
	ldr	x0, [sp], #8
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
