	.text
	.globl	f
	.type	f,@function
f:
	mov	w8, #0x2345
	movk	w8, #0x7f81, lsl #16
	dup	v0.4s, w8
	bfcvtn	v0.4h, v0.4s
	fmov	x0, d0
	ret
.Lfunc_end0:
	.size	f, .-f
