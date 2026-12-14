	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	sminp v0.8b, v0.8b, v1.8b
	ret
	.size	f, .-f
