	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
.Lpcrel_hi0:
	auipc	a0, %pcrel_hi(g+8)
	lw	a0, %pcrel_lo(.Lpcrel_hi0)(a0)
	ret
	.size	f, .-f

	.data
	.globl	g
	.p2align	2
	.type	g,@object
g:
	.word	1
	.word	2
	.word	3
	.word	4
	.size	g, 16
