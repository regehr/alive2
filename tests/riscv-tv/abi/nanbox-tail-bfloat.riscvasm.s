	.text
	.file	1 "foo.ll"
	.globl	nanbox_tail_bfloat
	.type	nanbox_tail_bfloat,@function
nanbox_tail_bfloat:
	li	t0, -65536
	or	t0, a0, t0
	fmv.d.x	fa1, t0
	.loc	1 2 0
	tail	consume
.Lfunc_end0:
	.size	nanbox_tail_bfloat, .-nanbox_tail_bfloat
