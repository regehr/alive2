	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	fcvtzu v0.2s, v0.2s, #29
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
