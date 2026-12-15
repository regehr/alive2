	.text
	.globl	f
	.type	f,@function
f:
	mov	w8, #0x2345
	movk	w8, #0xff81, lsl #16
	fmov	s0, w8
	bfcvt	h0, s0
	fmov	w0, s0
	ret
.Lfunc_end0:
	.size	f, .-f
