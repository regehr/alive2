	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	ld1 { v0.d }[1], [x0], x1
	ret
	.size	f, .-f
