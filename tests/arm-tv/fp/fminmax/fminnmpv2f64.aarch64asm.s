	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	.cfi_startproc
	fminnmp	v0.2d, v0.2d, v1.2d
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
	.cfi_endproc

	.section	".note.GNU-stack","",@progbits
