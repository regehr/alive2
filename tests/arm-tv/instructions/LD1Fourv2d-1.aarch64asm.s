	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	ld1	{ v0.2d, v1.2d, v2.2d, v3.2d }, [x0]
	add	v0.2d, v0.2d, v1.2d
	add	v0.2d, v0.2d, v2.2d
	add	v0.2d, v0.2d, v3.2d
	addp	d0, v0.2d
	fmov	x0, d0
	ret
	.size	f, .-f
