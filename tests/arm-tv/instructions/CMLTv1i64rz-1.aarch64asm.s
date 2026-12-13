	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	cmlt d0, d0, #0
	ret
	.size	f, .-f
