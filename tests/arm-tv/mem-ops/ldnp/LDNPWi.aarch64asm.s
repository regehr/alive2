	.text
	.globl	f
	.type	f,@function
f:
	ldnp w2, w3, [x0, #-4]
	stp w2, w3, [x1]
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
