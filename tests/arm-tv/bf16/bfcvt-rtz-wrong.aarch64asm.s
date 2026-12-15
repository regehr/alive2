	.text
	.globl	f
	.type	f,@function
f:
	fmov	w8, s0
	lsr	w8, w8, #16
	fmov	s0, w8
	ret
.Lfunc_end0:
	.size	f, .-f
