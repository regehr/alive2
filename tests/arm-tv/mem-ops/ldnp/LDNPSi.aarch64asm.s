	.text
	.globl	f
	.type	f,@function
f:
	ldnp s2, s3, [x0, #-4]
	stp s2, s3, [x1]
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
