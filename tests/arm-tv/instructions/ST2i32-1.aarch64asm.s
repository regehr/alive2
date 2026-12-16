	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	st2	{ v0.s, v1.s }[3], [x0]
	ret
	.size	f, .-f
