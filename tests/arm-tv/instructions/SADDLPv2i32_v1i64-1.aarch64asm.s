	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	saddlp v0.1d, v0.2s
	ret
	.size	f, .-f
