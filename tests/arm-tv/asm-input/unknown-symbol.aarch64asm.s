	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	adrp	x0, nosuch
	ret
	.size	f, .-f
