	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	uadalp v0.2s, v1.4h
	ret
	.size	f, .-f
