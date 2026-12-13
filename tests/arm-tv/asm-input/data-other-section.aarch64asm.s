	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	.pushsection .rodata
	.word 42
	.popsection
	add	x0, x0, #1
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
