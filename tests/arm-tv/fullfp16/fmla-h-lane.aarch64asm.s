	.text
	.globl	f
	.type	f,@function
f:
	fmov	h0, #1.0
	fmov	h1, #3.0
	fmov	v2.8h, #3.0
	mov	w8, #0x3800
	mov	v2.h[3], w8
	fmla	h0, h1, v2.h[3]
	fmov	w0, s0
	ret
.Lfunc_end0:
	.size	f, .-f
