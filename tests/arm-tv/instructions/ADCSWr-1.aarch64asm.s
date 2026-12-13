	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	cmp w2, w3
	adcs w8, w0, w1
	cset w0, hs
	ret
	.size	f, .-f
