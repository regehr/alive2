	.text
	.globl	f
	.type	f,@function
f:
	ldnp q2, q3, [x0, #-16]
	stp q2, q3, [x1]
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
