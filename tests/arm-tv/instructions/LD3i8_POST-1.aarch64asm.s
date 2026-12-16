	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	ld3	{ v0.b, v1.b, v2.b }[15], [x0], #3
	eor	v0.16b, v0.16b, v1.16b
	eor	v0.16b, v0.16b, v2.16b
	str	q0, [x0]
	ret
	.size	f, .-f
