	.text
	.globl	f
	.type	f,@function
f:
	fmov	v0.2s, #1.0
	mov	w8, #0x5
	movk	w8, #0x7fc0, lsl #16
	dup	v1.2s, w8
	faddp	v0.2s, v0.2s, v1.2s
	fmov	x0, d0
	ret
.Lfunc_end0:
	.size	f, .-f
