	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	ldp d0, d1, [x0, #8]!
	fsub d0, d0, d1
	ret
	.size	f, .-f
