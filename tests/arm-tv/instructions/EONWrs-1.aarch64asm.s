	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	eon	w0, w0, w1, lsl #3
	ret
	.size	f, .-f
