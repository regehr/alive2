	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	stp	x29, x30, [sp, #-16]!
	bl	ext+4
	ldp	x29, x30, [sp], #16
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
