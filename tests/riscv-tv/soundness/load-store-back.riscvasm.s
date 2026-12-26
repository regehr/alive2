	.text
	.globl	f
	.type	f,@function
f:
	ld	a1, 0(a0)
	sd	a1, 0(a0)
	mv	a0, a1
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
