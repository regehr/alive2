	.text
	.globl	f
	.p2align	1
	.type	f,@function
f:
	beqz	a0, .LBB0_2
	ret
.LBB0_2:
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
