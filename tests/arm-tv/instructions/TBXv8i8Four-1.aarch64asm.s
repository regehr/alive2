	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	tbx v0.8b, {v1.16b, v2.16b, v3.16b, v4.16b}, v5.8b
	ret
	.size	f, .-f
