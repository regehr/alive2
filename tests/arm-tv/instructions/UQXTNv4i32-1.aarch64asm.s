	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	uqxtn2 v0.4s, v1.2d
	ret
	.size	f, .-f
