	.option	norvc
	.text
	.globl	f
	.type	f,@function
f:
	j	4
	li	a0, 0
	ret
.L2:
	ret
.L3:
	ret
.L4:
	li	a0, 4
	ret
.Lfunc_end0:
	.size	f, .-f
