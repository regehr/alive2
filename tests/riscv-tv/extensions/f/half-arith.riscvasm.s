	.attribute	5, "rv64i2p1_f2p2_d2p2_zfa1p0_zfh1p0"
	.text
	.globl	test
	.type	test,@function
test:
	fadd.h	ft0, fa0, fa1
	fsh	ft0, 0(a0)
	fsub.h	ft0, fa0, fa1
	fsh	ft0, 2(a0)
	fmul.h	ft0, fa0, fa1
	fsh	ft0, 4(a0)
	ret
	.size	test, .-test
