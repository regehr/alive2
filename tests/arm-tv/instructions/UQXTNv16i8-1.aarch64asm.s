	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	uqxtn2 v0.16b, v1.8h
	ret
	.size	f, .-f
