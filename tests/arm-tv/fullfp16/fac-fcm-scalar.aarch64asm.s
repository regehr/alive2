	.text
	.globl	f
	.type	f,@function
f:
	fmov	h1, #-2.0
	fmov	h2, #1.0
	facge	h3, h1, h2
	mov	w8, #0x7fc00000
	fmov	s4, w8
	fmov	s5, #1.0
	facgt	s4, s4, s5
	movi	d6, #0
	mov	w8, #0x8000
	fmov	h7, w8
	fcmeq	h6, h6, h7
	mov	x8, #0x8000000000000000
	fmov	d16, x8
	fcmle	d16, d16, #0.0
	fcmlt	h7, h7, #0.0
	fmov	w9, s3
	and	w0, w9, #1
	fmov	w9, s4
	and	w9, w9, #2
	orr	w0, w0, w9
	fmov	w9, s6
	and	w9, w9, #4
	orr	w0, w0, w9
	fmov	x9, d16
	and	x9, x9, #8
	orr	w0, w0, w9
	fmov	w9, s7
	and	w9, w9, #16
	orr	w0, w0, w9
	ret
.Lfunc_end0:
	.size	f, .-f
