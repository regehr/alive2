	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	cmp x2, x3
	adc x0, x0, x1
	ret
	.size	f, .-f
