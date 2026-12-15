	.attribute	4, 16
	.attribute	5, "rv64i2p1_f2p2_d2p2_zfh1p0_zfa1p0"
	.text
	.globl	fleq_h
	.type	fleq_h,@function
fleq_h:
	fleq.h	a0, fa0, fa1
	ret
	.size	fleq_h, .-fleq_h
