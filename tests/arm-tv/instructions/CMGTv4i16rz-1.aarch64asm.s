	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	cmgt v0.4h, v0.4h, #0
	ret
	.size	f, .-f
