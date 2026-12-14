	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	ssra v0.2s, v1.2s, #5
	ret
	.size	f, .-f
