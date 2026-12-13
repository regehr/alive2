	.arch_extension fp16
	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	fmov	s0, w0
	fcvtzu	w0, h0
	ret
	.size	f, .-f
