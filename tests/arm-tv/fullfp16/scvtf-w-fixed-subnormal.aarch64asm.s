	.text
	.globl	f
	.type	f,@function
f:
	mov	w0, #4129
	scvtf	h0, w0, #30
	fmov	w0, s0
	ret
.Lfunc_end0:
	.size	f, .-f
