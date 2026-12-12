	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	eor x0, x1, #0x7ffffffffffffffe
	ret
