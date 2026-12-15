	.text
	.globl	f
	.type	f,@function
f:
	mov	x0, #1
	movk	x0, #0x4008, lsl #48
	scvtf	h0, x0, #50
	fmov	w0, s0
	ret
.Lfunc_end0:
	.size	f, .-f
