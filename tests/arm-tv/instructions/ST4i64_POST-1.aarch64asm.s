	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	st4	{ v0.d, v1.d, v2.d, v3.d }[1], [x0], x1
	str	q3, [x0]
	ret
	.size	f, .-f
