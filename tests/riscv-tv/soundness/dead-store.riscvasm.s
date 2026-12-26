	.text
	.globl	f
	.type	f,@function
f:
	sd	zero, 400(sp)
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
