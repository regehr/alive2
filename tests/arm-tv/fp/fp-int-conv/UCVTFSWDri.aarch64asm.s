	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	ucvtf d0, w0, #3
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
