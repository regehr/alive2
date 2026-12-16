	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	movi	v2.4h, #128, lsl #8
	sqrdmlah	v0.4h, v1.4h, v2.4h
	ret
	.size	f, .-f
