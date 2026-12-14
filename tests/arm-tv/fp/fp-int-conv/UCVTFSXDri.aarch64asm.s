	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	ucvtf d0, x0, #3
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
