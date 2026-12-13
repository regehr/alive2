	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	adrp	x8, k
	ldr	x0, [x8, :lo12:k]
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f

	.section	.data.rel.ro,"aw",@progbits
	.globl	k
	.p2align	3
k:
	.xword	5
	.size	k, 8
