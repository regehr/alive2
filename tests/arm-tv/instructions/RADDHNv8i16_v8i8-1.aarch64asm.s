	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	raddhn v0.8b, v0.8h, v1.8h
	ret
	.size	f, .-f
