	.arch_extension fp16
	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	ucvtf h0, w0
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
