	.text
	.globl	f
	.type	f,@function
f:
	ld	a2, 0(a0)
	beqz	a1, .Lno
	mv	a0, a2
	ret
.Lno:
	li	a0, 0
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
