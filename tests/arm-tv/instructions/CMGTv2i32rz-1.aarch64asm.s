	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	cmgt v0.2s, v0.2s, #0
	ret
	.size	f, .-f
