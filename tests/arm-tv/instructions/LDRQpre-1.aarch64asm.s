	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	ldr q0, [x0, #16]!
	ret
	.size	f, .-f
