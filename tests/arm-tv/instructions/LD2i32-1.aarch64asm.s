	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	ld2	{ v0.s, v1.s }[1], [x0]
	add	v0.4s, v0.4s, v1.4s
	ret
	.size	f, .-f
