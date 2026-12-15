	.text
	.globl	f
	.type	f,@function
f:
	fmov	h0, #1.0
	fcvtzu	w0, h0, #20
	ret
.Lfunc_end0:
	.size	f, .-f
