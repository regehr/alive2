	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	st3	{ v0.h, v1.h, v2.h }[5], [x0], #6
	str	q0, [x0]
	ret
	.size	f, .-f
