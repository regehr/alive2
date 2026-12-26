	.text
	.globl	f
	.type	f,@function
f:
	ldnp d2, d3, [x0, #-8]
	stp d2, d3, [x1]
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
