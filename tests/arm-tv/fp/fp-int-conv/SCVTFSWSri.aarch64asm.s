	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	scvtf s0, w0, #32
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
