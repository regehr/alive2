	.text
	.globl	f
	.type	f,@function
f:
	mov	w8, #0x4100
	fmov	h1, w8
	mov	w8, #0xc100
	fmov	h2, w8
	fcvtas	h0, h1
	fcvtns	h3, h1
	fcvtms	h4, h2
	fcvtpu	h5, h1
	mov	v0.h[1], v3.h[0]
	mov	v0.h[2], v4.h[0]
	mov	v0.h[3], v5.h[0]
	fmov	x0, d0
	ret
.Lfunc_end0:
	.size	f, .-f
