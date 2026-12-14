	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	fmov s0, w0
	ucvtf s0, s0, #11
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
