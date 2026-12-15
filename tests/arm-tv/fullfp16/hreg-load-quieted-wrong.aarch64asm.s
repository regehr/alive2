	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	ldr	h0, [x0]
	fcvt	s0, h0
	fcvt	h0, s0
	ret
.Lfunc_end0:
	.size	f, .-f
