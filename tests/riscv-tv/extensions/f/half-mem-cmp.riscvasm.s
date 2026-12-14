	.attribute	5, "rv64i2p1_f2p2_d2p2_zfa1p0_zfh1p0"
	.text
	.globl	test
	.type	test,@function
test:
	flh	ft0, 0(a0)
	fround.h	ft1, ft0, rtz
	fsh	ft1, 0(a1)
	feq.h	a0, ft0, fa0
	ret
	.size	test, .-test
