	.text
	.globl	f
	.type	f,@function
f:
	fmov s0, #1.0
	fmov s1, #3.0
	fabd s0, s0, s1
	fmov w0, s0
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
