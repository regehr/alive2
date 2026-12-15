	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	adr	x0, g+4
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
	.data
	.globl	g
	.p2align	2
g:
	.zero	16
	.size	g, 16
