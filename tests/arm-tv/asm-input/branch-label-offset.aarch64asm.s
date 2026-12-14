	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	cbz	x0, .L1+4
.L1:
	nop
	ret
	.size	f, .-f
