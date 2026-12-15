	.text
	.globl	nanbox_return_bfloat_wrong
	.type	nanbox_return_bfloat_wrong,@function
nanbox_return_bfloat_wrong:
	li	t0, 0x7fc0
	fmv.w.x	fa0, t0
	ret
.Lfunc_end0:
	.size	nanbox_return_bfloat_wrong, .-nanbox_return_bfloat_wrong
