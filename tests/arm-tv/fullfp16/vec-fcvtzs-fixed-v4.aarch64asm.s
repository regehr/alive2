	.text
	.globl	f
	.type	f,@function
f:
	mov	x8, #0x3c00
	movk	x8, #0x7bff, lsl #16
	movk	x8, #0xb800, lsl #32
	movk	x8, #0x7e00, lsl #48
	fmov	d0, x8
	fcvtzs	v0.4h, v0.4h, #4
	fmov	x0, d0
	ret
.Lfunc_end0:
	.size	f, .-f
