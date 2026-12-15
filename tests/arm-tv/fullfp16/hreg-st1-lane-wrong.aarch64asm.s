	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	st1	{ v0.h }[1], [x0]
	ret
.Lfunc_end0:
	.size	f, .-f
