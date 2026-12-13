	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	.pushsection .text.other,"ax",@progbits
	add	x0, x0, #1
	.popsection
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
