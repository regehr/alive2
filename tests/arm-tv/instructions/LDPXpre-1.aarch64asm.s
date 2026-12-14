	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	ldp x1, x2, [x0, #16]!
	add x0, x1, x2
	ret
	.size	f, .-f
