	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	cmp	w2, w3
	sbcs	w8, w0, w1
	cset	w0, lo
	ret
	.size	f, .-f
