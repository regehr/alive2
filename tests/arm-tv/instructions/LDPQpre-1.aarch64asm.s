	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	ldp q0, q1, [x0, #32]!
	sub v0.4s, v0.4s, v1.4s
	ret
	.size	f, .-f
