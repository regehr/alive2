	.text
	.globl	f
	.type	f,@function
f:
	fcvt.bf16.s	fa0, fa0, rtz
	ret
.Lfunc_end0:
	.size	f, .-f
