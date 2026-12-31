	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	adrp	x0, :pg_hi21_nc:global
	movk	x0, #:prel_g3:global+4294967296
	add	x0, x0, :lo12:global
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
