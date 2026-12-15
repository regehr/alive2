	.text
	.globl	f
	.type	f,@function
f:
	mov	w8, #0x7c00
	dup	v0.4h, w8
	movi	d1, #0
	mov	w8, #0x7e05
	dup	v2.4h, w8
	fmla	v2.4h, v0.4h, v1.4h
	fmov	x0, d2
	ret
.Lfunc_end0:
	.size	f, .-f
