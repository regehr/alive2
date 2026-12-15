	.attribute	4, 16
	.attribute	5, "rv64i2p1_f2p2_d2p2_zfh1p0_zfa1p0"
	.text
	.globl	fmaxm_h
	.type	fmaxm_h,@function
fmaxm_h:
	fmaxm.h	ft0, fa0, fa1
	fmv.x.h	a0, ft0
	ret
	.size	fmaxm_h, .-fmaxm_h
