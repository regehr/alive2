	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	ldr q0, [x0, w1, sxtw #4]
	ret
	.size	f, .-f
