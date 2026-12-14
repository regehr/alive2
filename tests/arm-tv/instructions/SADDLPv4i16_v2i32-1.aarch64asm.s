	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	saddlp v0.2s, v0.4h
	ret
	.size	f, .-f
