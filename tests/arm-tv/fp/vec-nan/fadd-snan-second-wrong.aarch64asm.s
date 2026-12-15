	.text
	.globl	f
	.type	f,@function
f:
	mov	w8, #0x1
	movk	w8, #0x7fc0, lsl #16
	dup	v0.2s, w8
	mov	w8, #0x2
	movk	w8, #0x7f80, lsl #16
	dup	v1.2s, w8
	fadd	v0.2s, v0.2s, v1.2s
	fmov	x0, d0
	ret
.Lfunc_end0:
	.size	f, .-f
