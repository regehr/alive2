	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	bic v0.8h, #255, lsl #8
	uaddlv s0, v0.8h
	fmov w0, s0
	ret
	.size	f, .-f
