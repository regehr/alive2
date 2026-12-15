	.text
	.globl	f
	.type	f,@function
f:
	mov	w8, #0x7c01
	fmov	h0, w8
	frintm	h0, h0
	fmov	w0, h0
	ret
.Lfunc_end0:
	.size	f, .-f
