	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	ucvtf v0.2d, v0.2d, #32
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
