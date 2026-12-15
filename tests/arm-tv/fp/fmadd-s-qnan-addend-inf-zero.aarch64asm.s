	.text
	.globl	f
	.type	f,@function
f:
	mov	w8, #0x7f800000
	fmov	s0, w8
	fmov	s1, wzr
	mov	w8, #0x5
	movk	w8, #0x7fc0, lsl #16
	fmov	s2, w8
	fmadd	s0, s0, s1, s2
	fmov	w0, s0
	ret
.Lfunc_end0:
	.size	f, .-f
