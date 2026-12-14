	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	tbx v0.8b, {v1.16b, v2.16b}, v3.8b
	ret
	.size	f, .-f
