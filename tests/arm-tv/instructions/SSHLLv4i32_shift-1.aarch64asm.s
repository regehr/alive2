	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	sshll2 v0.2d, v0.4s, #7
	ret
	.size	f, .-f
