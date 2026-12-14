	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	cmgt v0.16b, v0.16b, #0
	ret
	.size	f, .-f
