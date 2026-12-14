	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	b	.L2
.L1:
	ret
.L2:
	cbz	w0, .L1
	.size	f, .-f
