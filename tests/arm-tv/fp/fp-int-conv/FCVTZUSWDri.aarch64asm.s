	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	fcvtzu w0, d0, #31
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
