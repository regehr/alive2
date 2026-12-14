	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	saddlp v0.4h, v0.8b
	ret
	.size	f, .-f
