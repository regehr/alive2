	.attribute	4, 16
	.attribute	5, "rv64i2p1_f2p2_d2p2_zfh1p0_zfa1p0"
	.text
	.globl	fltq_h
	.type	fltq_h,@function
fltq_h:
	fltq.h	a0, fa0, fa1
	ret
	.size	fltq_h, .-fltq_h
