	.text
	.globl	f
	.type	f,@function
f:
	mov	x8, #0xfffc
	movk	x8, #0x7fff, lsl #16
	movk	x8, #0x1, lsl #32
	movk	x8, #0x3, lsl #48
	fmov	d0, x8
	ucvtf	v0.4h, v0.4h, #2
	fmov	x0, d0
	ret
.Lfunc_end0:
	.size	f, .-f
