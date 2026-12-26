	.text
	.globl	f
	.type	f,@function
f:
	ld	a0, 0(sp)
	sd	zero, 8(sp)
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
