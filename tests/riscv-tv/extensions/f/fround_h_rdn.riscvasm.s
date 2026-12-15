	.attribute	4, 16
	.attribute	5, "rv64i2p1_f2p2_d2p2_zfh1p0_zfa1p0"
	.text
	.globl	fround_h_rdn
	.type	fround_h_rdn,@function
fround_h_rdn:
	fround.h	ft0, fa0, rdn
	fmv.x.h	a0, ft0
	ret
	.size	fround_h_rdn, .-fround_h_rdn
