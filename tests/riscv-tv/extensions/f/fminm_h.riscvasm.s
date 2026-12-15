	.attribute	4, 16
	.attribute	5, "rv64i2p1_f2p2_d2p2_zfh1p0_zfa1p0"
	.text
	.globl	fminm_h
	.type	fminm_h,@function
fminm_h:
	fminm.h	ft0, fa0, fa1
	fmv.x.h	a0, ft0
	ret
	.size	fminm_h, .-fminm_h
