	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	suqadd v0.4s, v1.4s
	ret
	.size	f, .-f
