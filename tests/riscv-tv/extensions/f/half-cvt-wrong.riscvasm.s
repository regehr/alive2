	.attribute	5, "rv64i2p1_f2p2_d2p2_zfh1p0"
	.text
	.globl	test
	.type	test,@function
test:
	fcvt.h.lu	fa0, a0
	ret
	.size	test, .-test
