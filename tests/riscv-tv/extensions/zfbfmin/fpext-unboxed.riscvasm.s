	.text
	.globl	f
	.type	f,@function
f:
	fmv.h.x	fa5, a0
	fcvt.s.bf16	fa0, fa5
	ret
.Lfunc_end0:
	.size	f, .-f
