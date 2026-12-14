	.arch_extension fp16
	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	fcvtzu	w0, h0
	ret
	.size	f, .-f
