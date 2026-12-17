	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	adr	x0, .Ltmp0
	adr	x1, .Ltmp1
.Ltmp1:
	sub	x0, x0, x1
.Ltmp0:
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
