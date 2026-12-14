	.attribute	5, "rv64i2p1_f2p2_d2p2_zfa1p0_zfh1p0"
	.text
	.globl	test
	.type	test,@function
test:
	fmadd.h	ft0, fa0, fa1, fa2
	fmsub.h	ft0, ft0, fa1, fa2
	fnmadd.h	ft0, ft0, fa1, fa2
	fnmsub.h	fa0, ft0, fa1, fa2
	ret
	.size	test, .-test
