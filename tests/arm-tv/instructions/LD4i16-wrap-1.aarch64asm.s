	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	mov	v30.16b, v0.16b
	mov	v31.16b, v1.16b
	mov	v0.16b, v2.16b
	mov	v1.16b, v3.16b
	ld4	{ v30.h, v31.h, v0.h, v1.h }[7], [x0]
	movi	v4.8h, #3
	movi	v5.8h, #5
	movi	v6.8h, #7
	mul	v30.8h, v30.8h, v4.8h
	add	v30.8h, v30.8h, v31.8h
	mul	v30.8h, v30.8h, v5.8h
	add	v30.8h, v30.8h, v0.8h
	mul	v30.8h, v30.8h, v6.8h
	add	v0.8h, v30.8h, v1.8h
	ret
	.size	f, .-f
