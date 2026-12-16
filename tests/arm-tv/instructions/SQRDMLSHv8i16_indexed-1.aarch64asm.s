	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	movi	v2.8h, #128, lsl #8
	sqrdmlsh	v0.8h, v1.8h, v2.h[5]
	ret
	.size	f, .-f
