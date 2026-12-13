	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	cmgt v0.8b, v0.8b, #0
	ret
	.size	f, .-f
