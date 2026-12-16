	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	movi	v2.2s, #128, lsl #24
	sqrdmlsh	v0.2s, v1.2s, v2.2s
	ret
	.size	f, .-f
