	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	adrp	x0, g+8
	add	x0, x0, :lo12:g+8
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f

	.type	g,@object
	.bss
	.globl	g
	.p2align	2
g:
	.zero	16
	.size	g, 16
