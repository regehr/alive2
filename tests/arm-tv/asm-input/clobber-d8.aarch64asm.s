	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	.cfi_startproc
	fmov	d8, xzr
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
	.cfi_endproc
