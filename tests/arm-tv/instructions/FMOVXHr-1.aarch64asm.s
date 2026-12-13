	.arch_extension fp16
	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	fmov h0, x0
	fmov x0, d0
	ret
	.size	f, .-f
