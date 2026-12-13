	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	cmp	w2, w3
	sbc	w0, w0, w1
	ret
	.size	f, .-f
