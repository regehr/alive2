	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	ld2	{ v0.d, v1.d }[0], [x0], x1
	str	q1, [x0]
	ret
	.size	f, .-f
