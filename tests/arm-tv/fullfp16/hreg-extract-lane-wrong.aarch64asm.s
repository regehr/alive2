	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	mov	h0, v0.h[2]
	ret
.Lfunc_end0:
	.size	f, .-f
