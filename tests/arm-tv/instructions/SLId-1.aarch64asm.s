	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	sli d0, d1, #12
	ret
	.size	f, .-f
