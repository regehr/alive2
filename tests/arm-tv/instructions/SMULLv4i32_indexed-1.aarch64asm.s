	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	mvni v1.4s, #2
	smull2 v0.2d, v0.4s, v1.s[3]
	ret
	.size	f, .-f
