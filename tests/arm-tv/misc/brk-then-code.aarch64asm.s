	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	cbnz	x0, .LBB0_2
	brk	#1
	mov	x0, #7
.LBB0_2:
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
