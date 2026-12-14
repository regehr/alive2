	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	fcvtnu v0.4s, v0.4s
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
