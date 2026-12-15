	.text
	.globl	f
	.type	f,@function
f:
	csrw	frm, a0
	fadd.s	fa0, fa0, fa1
	ret
.Lfunc_end0:
	.size	f, .-f
