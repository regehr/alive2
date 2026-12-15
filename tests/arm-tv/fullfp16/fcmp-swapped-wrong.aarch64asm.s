	.text
	.globl	f
	.type	f,@function
f:
	fcmp	h1, h0
	cset	w0, mi
	ret
.Lfunc_end0:
	.size	f, .-f
