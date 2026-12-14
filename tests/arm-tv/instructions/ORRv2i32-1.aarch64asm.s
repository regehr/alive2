	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	orr v0.2s, #0x12, lsl #8
	ret
	.size	f, .-f
