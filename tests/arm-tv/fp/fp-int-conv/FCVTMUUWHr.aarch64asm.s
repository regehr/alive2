	.arch_extension fp16
	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	fcvtmu w0, h0
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
