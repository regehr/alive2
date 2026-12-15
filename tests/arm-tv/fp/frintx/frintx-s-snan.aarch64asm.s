	.text
	.globl	f
	.type	f,@function
f:
	mov	w8, #0x1
	movk	w8, #0x7f80, lsl #16
	fmov	s0, w8
	frintx	s0, s0
	fmov	w0, s0
	ret
.Lfunc_end0:
	.size	f, .-f
