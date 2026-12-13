	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	adrp	x8, g
	add	x8, x8, :lo12:g
	ldur	x0, [x8, #8]
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
	.data
	.globl	x
	.p2align	3
x:
	.xword	0
	.size x, 8
	.globl	g
	.p2align	3
g:
	.byte	1
	.xword	x
	.size	g, 9
