	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	fcvtpu x0, s0
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
