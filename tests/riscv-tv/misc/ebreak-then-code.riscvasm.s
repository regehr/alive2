	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	bnez	a0, .LBB0_2
	ebreak
	li	a0, 7
.LBB0_2:
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
