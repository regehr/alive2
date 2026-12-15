	.text
	.globl	f
	.type	f,@function
f:
	mov	w0, #65520
	ucvtf	h0, w0, #2
	fmov	w0, s0
	ret
.Lfunc_end0:
	.size	f, .-f
