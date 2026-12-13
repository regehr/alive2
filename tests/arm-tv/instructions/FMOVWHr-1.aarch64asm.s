	.arch_extension fp16
	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	fmov h0, w0
	fmov w0, s0
	ret
	.size	f, .-f
