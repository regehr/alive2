	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	movi	v2.16b, #128
	sdot	v0.4s, v1.16b, v2.16b
	ret
	.size	f, .-f
