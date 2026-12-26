	.text
	.globl	f
	.type	f,@function
f:
	ldnp x2, x3, [x0, #-8]
	stp x2, x3, [x1]
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
