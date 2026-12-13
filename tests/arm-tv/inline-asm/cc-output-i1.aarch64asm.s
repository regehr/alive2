	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	cmp	x0, #0
	cset	w0, eq
	ret
	.size	f, .-f
