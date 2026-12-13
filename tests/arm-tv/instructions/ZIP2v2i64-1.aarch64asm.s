	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	zip2 v0.2d, v0.2d, v1.2d
	ret
	.size	f, .-f
