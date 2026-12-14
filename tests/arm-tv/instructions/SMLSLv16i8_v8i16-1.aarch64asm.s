	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	movi v2.16b, #253
	smlsl2 v0.8h, v1.16b, v2.16b
	ret
	.size	f, .-f
