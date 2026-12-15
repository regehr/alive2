	.text
	.globl	f
	.type	f,@function
f:
	mov	w8, #0xfe05
	dup	v0.4h, w8
	fmov	v1.4h, #1.0
	fabd	v0.4h, v0.4h, v1.4h
	fmov	x0, d0
	ret
.Lfunc_end0:
	.size	f, .-f
