	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	fmov d0, x0
	ucvtf d0, d0, #64
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
