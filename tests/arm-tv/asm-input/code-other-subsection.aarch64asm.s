	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	.subsection 1
	add	x0, x0, #1
	.subsection 0
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
