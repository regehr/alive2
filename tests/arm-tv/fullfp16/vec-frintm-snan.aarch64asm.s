	.text
	.globl	f
	.type	f,@function
f:
	mov	w8, #0x7c01
	dup	v0.4h, w8
	frintm	v0.4h, v0.4h
	fmov	x0, d0
	ret
.Lfunc_end0:
	.size	f, .-f
