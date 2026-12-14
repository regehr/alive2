	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	orr v0.4h, #0x34, lsl #8
	ret
	.size	f, .-f
