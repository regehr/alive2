	.text
	.globl	f
	.type	f,@function
f:
	fmadd	h0, h2, h1, h0
	ret
.Lfunc_end0:
	.size	f, .-f
