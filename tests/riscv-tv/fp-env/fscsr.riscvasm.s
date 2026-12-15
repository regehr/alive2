	.text
	.globl	f
	.type	f,@function
f:
	fscsr	a0
	fadd.s	fa0, fa0, fa1
	ret
.Lfunc_end0:
	.size	f, .-f
