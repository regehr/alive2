	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	mvni v1.8h, #2
	smull2 v0.4s, v0.8h, v1.h[5]
	ret
	.size	f, .-f
