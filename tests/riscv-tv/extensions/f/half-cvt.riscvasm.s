	.attribute	5, "rv64i2p1_f2p2_d2p2_zfa1p0_zfh1p0"
	.text
	.globl	test
	.type	test,@function
test:
	fcvt.h.wu	ft0, a0
	fcvt.h.l	ft1, a1
	fcvt.h.lu	ft2, a2
	fadd.h	ft0, ft0, ft1
	fadd.h	fa0, ft0, ft2
	ret
	.size	test, .-test
