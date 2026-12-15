	.text
	.globl	f
	.type	f,@function
f:
	fsrmi	1
	fadd.s	fa0, fa0, fa1
	ret
.Lfunc_end0:
	.size	f, .-f
