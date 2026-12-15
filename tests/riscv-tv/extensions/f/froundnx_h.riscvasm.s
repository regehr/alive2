	.attribute	4, 16
	.attribute	5, "rv64i2p1_f2p2_d2p2_zfh1p0_zfa1p0"
	.text
	.globl	froundnx_h
	.type	froundnx_h,@function
froundnx_h:
	froundnx.h	ft0, fa0
	fmv.x.h	a0, ft0
	ret
	.size	froundnx_h, .-froundnx_h
